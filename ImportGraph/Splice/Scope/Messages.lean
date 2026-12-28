/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Parser
public import ImportGraph.Splice.Scope.Capsule.Validate
public import ImportGraph.Splice.Scope.RunInScope

import ImportGraph.Lean.Message
import ImportGraph.Lean.Syntax
import ImportGraph.Splice.Scope.Capsule.Syntax

/-!
# Reporting how going to another scope went

These log what the stages of `runInScope` found (see `ImportGraph.Splice.Scope.Divergence`).

When entering a scope, each message is placed on the part of the scope specification it concerns.
Those which do not concern any part, such as about what the scope has beyond the specification, are
logged separately, so that they can be shown elsewhere. When restoring the scopes there were, there
is nothing to point to, so the messages are placed on the current ref, and say which scope they are
about.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph ImportGraph.Splice

/-! ## The parts of a scope specification -/

-- Where a scope specification specifies something, if it does: the identifier, where there is one.
private structure Locations where
  modifiers? : Option Syntax := none
  universes? : Option Syntax := none
  namespace? : Option Ident := none
  variables? : Option Syntax := none
  universe? : Name → Option Syntax := fun _ => none
  -- `openIdent? decl name` is where `name` is in `decl`: the namespace or declaration it opens, or
  -- one it hides.
  openIdent? : OpenDecl → Name → Option Syntax := fun _ _ => none
  activeScope? : Name → Option Syntax := fun _ => none
  option? : Name → Option Syntax := fun _ => none
  variable? : ScopeCapsule.Var → Option Syntax := fun _ => none

-- The identifier for `name` in a single reified `open`. See `Locations.openIdent?`.
private def findOpenIdent? (name : Name) : TSyntax ``reifiedOpenDecl → Option Ident
  | `(reifiedOpenDecl| @$ns) => ns
  | `(reifiedOpenDecl| (@$ns hiding $hidden*)) =>
    (hidden.find? (ns.getId ++ ·.getId == name)).getD ns
  | `(reifiedOpenDecl| ($_ → @$declName)) => declName
  | _ => none

private def locationsIn : TSyntax ``scopeStx → Locations
  | `(scopeStx| $[$modifiers? section]? $[universe $universes?*]? $[namespace $namespace?]?
      $[$opens?]? $[$openScoped?]? $[$setOptions?]? $[$variables?]?) => {
    modifiers?, namespace?, variables?
    universes? := universes?.map (mkNullNode ·)
    -- If a universe is given twice, it is the second which cannot be declared.
    universe? name := do (← universes?).findRev? (·.getId == name)
    openIdent? decl name := do findOpenIdent? name (← Lean.OpenDecl.findSyntax? decl (← opens?))
    -- It need not be in the `open scoped`: opening a namespace activates it too, as does entering
    -- it.
    activeScope? ns :=
      (do Lean.OpenDecl.findScopeSyntax? ns (← openScoped?))
      <|> (do
        let decl ← (← Lean.OpenDecl.ofCmdSyntax? (← opens?)).find? fun
          | .simple ns' _ => ns' == ns
          | .explicit .. => false
        findOpenIdent? ns (← Lean.OpenDecl.findSyntax? decl (← opens?)))
      <|> (do guard (ns.isPrefixOf (← namespace?).getId); namespace?)
    option? name := do Lean.Options.findKeySyntax? name (← setOptions?)
    -- A variable in scope may come from elsewhere, so we look for the one specified.
    variable? v := do
      (← ScopeCapsule.Var.ofSyntax? (← variables?)).find? (·.isLike v) |>.map (·.ref) }
  | _ => {}

namespace Locations

private def error? (locations : Locations) : SpecificationError → Option Syntax
  | .universeDeclaredTwice name => locations.universe? name
  | .openUnknownNamespace decl name | .openUnknownConstant decl name =>
    locations.openIdent? decl name
  | .activateUnknownNamespace ns => locations.activeScope? ns
  | .unknownOption name => locations.option? name

private def change? (locations : Locations) : ScopeChange → Option Syntax
  | .declareUniverse name => locations.universe? name
  | .open decl@(.simple name _) | .open decl@(.explicit _ name) => locations.openIdent? decl name
  | .activate ns => locations.activeScope? ns
  | .setOption name _ => locations.option? name
  | .declareVariable v | .changeVariable v _ => locations.variable? v

private def header? (locations : Locations) : ScopeHeader → Option Syntax
  | .namespace _ => locations.namespace?
  | .section .. => locations.modifiers?

private def stackChange? (locations : Locations) : StackChange → Option Syntax
  | .modify change => locations.change? change
  | .enter header => locations.header? header

private def divergence? (locations : Locations) : Divergence → Option Syntax
  | .missing change => locations.change? change
  -- What is extra is not in the specification.
  | .extra _ | .extraModifiers _ => none
  | .missingModifiers _ => locations.modifiers?
  | .namespaceDiffers .. => locations.namespace?
  | .universeOrder .. => locations.universes?
  | .variableOrder .. => locations.variables?
  | .variableShadowed v _ => locations.variable? v

end Locations

/-! ## Logging -/

-- Logs that `intro` holds of all that is extra in `divergences`, if anything is.
private def logExtra (ref : Syntax) (severity : MessageSeverity) (intro : MessageData)
    (divergences : Array Divergence) (note : MessageData := m!"") : CommandElabM Unit := do
  let extra := divergences.filter (·.isExtra)
  unless extra.isEmpty do
    logAt ref (severity := severity)
      m!"{intro}{indentD (m!"\n".joinSep (extra.toList.map (·.toMessageData)))}{note}"

-- Logs `failure` at `ref`, but leaves Lean's own messages where they are if that is inside of
-- `spec`: e.g., one about the type of a variable is already on the identifier responsible.
-- `source?` says what we were doing, if `ref` does not.
private def logFailure (ref : Syntax) (failure : Directives.Failure) (spec : Syntax := .missing)
    (source? : Option MessageData := none) : CommandElabM Unit := do
  let change := match failure.change with
    | .modify change => m!"{change}"
    | .enter header => header.toMessageData
  let note := source?.elim m!"" (.note ·)
  match failure.reason with
  | .rejected command messages =>
    let fileMap ← getFileMap
    for msg in messages do
      -- Lean does not say which command this is about.
      let msg := source?.elim msg fun source => msg.note m!"{source}, for{indentD command}"
      if spec.containsPos (fileMap.ofPosition msg.pos) then logMessage msg else msg.relogAt ref
  | .otherEffect command effect =>
    let effect := if effect.isEmpty then m!" nothing" else
      indentD (m!"\n".joinSep (effect.toList.map toMessageData))
    logErrorAt ref m!"[DRAFT] Could not get{indentD change}\nas `{command}` does{effect}{note}"
  | .cannotBeWritten =>
    logErrorAt ref m!"There is no valid way to write `{change}` in source code.{note}"

/-! ## Reporting -/

def logSpecificationErrors (spec : TSyntax ``scopeStx) (errors : Array SpecificationError) :
    CommandElabM Unit :=
  for error in errors do
    logErrorAt ((locationsIn spec).error? error |>.getD spec) error.toMessageData

-- Logs how entering the scope that `spec` specifies went, on the parts of `spec` concerned. (For
-- what does not concern any, see `logUnspecified`.) What `tolerance` allows is only informative: it
-- says what the commands may do, not what is of interest.
def InScopeResult.logEntering {α} (result : InScopeResult α) (spec : TSyntax ``scopeStx)
    (tolerance : Tolerance) : CommandElabM Unit := do
  let fileMap ← getFileMap
  let locations := locationsIn spec
  let { directives := dirs, .. } := result.entering
  for (command, joined) in dirs.coalesce do
    for dir in joined do
      let ref := dir.effect.findSome? locations.stackChange? |>.getD spec
      for msg in dir.messages do
        -- As in `logFailure`.
        if spec.raw.containsPos (fileMap.ofPosition msg.pos) then logMessage msg else
          msg.relogAt ref
      -- This quotes the whole command, as that is what there is to see, but on what is responsible.
      let extra := dir.extra result.divergences
      unless extra.isEmpty do
        logAt ref (alsoToMessageData command extra)
          (if tolerance.addedOpens then .information else .warning)
  for failure in dirs.failures.reverse do
    logFailure (locations.stackChange? failure.change |>.getD spec) failure spec
  for divergence in result.divergences.filter (!dirs.explains ·) do
    if let some ref := locations.divergence? divergence then
      logAt ref divergence.toMessageData
        (if tolerance.allows divergence then .information else .warning)

-- Logs what is not as specified in the scope entered, but does not concern any part of `spec`, on
-- the current ref: mostly, what is there although `spec` does not specify it.
def InScopeResult.logUnspecified {α} (result : InScopeResult α) (spec : TSyntax ``scopeStx)
    (tolerance : Tolerance) : CommandElabM Unit := do
  let ref ← getRef
  let locations := locationsIn spec
  let { failedEnds, directives := dirs, .. } := result.entering
  for failure in failedEnds do logWarning failure.toMessageData
  let (tolerated, others) := result.divergences.filter (fun divergence =>
    !dirs.explains divergence && (locations.divergence? divergence).isNone)
    |>.partition tolerance.allows
  for (divergences, severity) in [(others, .warning), (tolerated, .information)] do
    for divergence in divergences do
      unless divergence.isExtra do logAt ref divergence.toMessageData severity
    logExtra ref severity m!"The entered scope has the following unintended parts:" divergences

-- Logs how restoring the scopes there were went, on the current ref.
def InScopeResult.logRestoring {α} (result : InScopeResult α) : CommandElabM Unit := do
  let ref ← getRef
  let { failedEnds, directives := dirs, .. } := result.restoring
  let all := result.restoredDivergences.flatMap (·.2)
  for failure in failedEnds do logWarning failure.toMessageData
  for (command, joined) in dirs.coalesce do
    let source := m!"[DRAFT] This is from restoring the scope, for{indentD command}"
    for dir in joined do
      for msg in dir.messages do (msg.note source).relogAt ref
    let extra := joined.flatMap (·.extra all)
    unless extra.isEmpty do
      logWarning m!"{alsoToMessageData command extra}{MessageData.note source}"
  for (element, divergences) in result.restoredDivergences do
    let source := m!"[DRAFT] This is from restoring {element.toMessageData}"
    let note := .note source
    if let some failure := dirs.failure? (.enter element.header) then
      logFailure ref failure (source? := source)
    for divergence in divergences do
      if let some failure := dirs.failureFor? divergence then
        logFailure ref failure (source? := source)
    let divergences := divergences.filter (!dirs.explains ·)
    for divergence in divergences do
      unless divergence.isExtra do logWarning m!"{divergence.toMessageData}{note}"
    logExtra ref .warning m!"The scope stack is restored but for the following, which cannot be \
      removed by ending scopes:" divergences note

end ImportGraph.Splice.Scope
