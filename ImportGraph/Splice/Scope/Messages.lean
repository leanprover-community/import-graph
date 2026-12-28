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
      (← ScopeCapsule.Var.ofSyntax? (← variables?)).find? (·.updateEq v) |>.map (·.narrowRef) }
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

private def mismatch? (locations : Locations) : Mismatch → Option Syntax
  | .namespaceDiffers .. => locations.namespace?
  | .universeOrder .. => locations.universes?
  | .variableOrder .. => locations.variables?
  | .variableShadowed v _ => locations.variable? v

end Locations

/-! ## Logging -/

/-- Logs what `toMessage` says of `extra`: as information of what is `tolerated`, and as a warning
of the rest. -/
private def logExtra (ref : Syntax) (extra : Array StackChange) (tolerated : ChangeKinds)
    (toMessage : Array StackChange → MessageData) : CommandElabM Unit := do
  let (allowed, others) := extra.partition tolerated.contains
  for (changes, severity) in [(others, .warning), (allowed, .information)] do
    unless changes.isEmpty do logAt ref (toMessage changes) severity

private def listed (changes : Array StackChange) : MessageData :=
  indentD (m!"\n".joinSep (changes.toList.map toMessageData))

/-- Says that `command` does `added` beyond what it is for. -/
private def alsoToMessageData (command : Command) (added : Array StackChange) : MessageData :=
  let opened := added.toList.filterMap fun | .modify (.open d) => some d | _ => none
  let activated := added.toList.filterMap fun | .modify (.activate ns) => some ns | _ => none
  if opened.length == added.size then m!"`{command}` also opens: {opened}"
  else if activated.length == added.size then m!"`{command}` also activates: {activated}"
  else m!"`{command}` also does{listed added}"

/-- What there is to say about `divergence` besides what is extra, and what a failure in `dirs`
already says: each with the part of the specification it is about, if there is one. -/
private def Locations.differences (locations : Locations) (dirs : Directives)
    (divergence : Divergence) (tolerance : Tolerance) :
    Array (Option Syntax × MessageData × MessageSeverity) :=
  (divergence.missing.filter (dirs.failure? · |>.isNone)).map (fun change =>
    (locations.stackChange? change, change.missingToMessageData, .warning))
  ++ divergence.mismatches.map fun mismatch =>
    (locations.mismatch? mismatch, mismatch.toMessageData,
      if tolerance.allowsMismatch mismatch then .information else .warning)

-- Logs `failure` at `ref`, but leaves Lean's own messages where they are if that is inside of
-- `spec`: e.g., one about the type of a variable is already on the identifier responsible.
-- `source?` says what we were doing, if `ref` does not.
private def logFailure (ref : Syntax) (failure : Directives.Failure) (spec : Syntax := .missing)
    (source? : Option MessageData := none) : CommandElabM Unit := do
  let note := source?.elim m!"" (.note ·)
  match failure.reason with
  | .hasError command messages =>
    let fileMap ← getFileMap
    for msg in messages do
      -- Lean does not say which command this is about.
      let msg := source?.elim msg fun source => msg.note m!"{source}, for{indentD command}"
      if spec.containsPos (fileMap.ofPosition msg.pos) then logMessage msg else msg.relogAt ref
  | .noProgress command effect =>
    let effect := if effect.isEmpty then m!" nothing" else listed effect
    logErrorAt ref m!"[DRAFT] Could not get{listed #[failure.change]}\n\
      as `{command}` does{effect}{note}"
  | .noSurfaceSyntax =>
    logErrorAt ref m!"There is no valid way to write `{failure.change}` in source code.{note}"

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
      logExtra ref (dir.effect.filter result.divergence.added.contains) tolerance.added
        (alsoToMessageData command)
  for failure in dirs.failures.reverse do
    logFailure (locations.stackChange? failure.change |>.getD spec) failure spec
  for (ref?, msg, severity) in locations.differences dirs result.divergence tolerance do
    if let some ref := ref? then logAt ref msg severity

-- Logs what is not as specified in the scope entered, but does not concern any part of `spec`, on
-- the current ref: mostly, what is there although `spec` does not specify it.
def InScopeResult.logUnspecified {α} (result : InScopeResult α) (spec : TSyntax ``scopeStx)
    (tolerance : Tolerance) : CommandElabM Unit := do
  let ref ← getRef
  let { failedEnds, directives := dirs, .. } := result.entering
  for failure in failedEnds do logWarning failure.toMessageData
  for (ref?, msg, severity) in (locationsIn spec).differences dirs result.divergence tolerance do
    if ref?.isNone then logAt ref msg severity
  logExtra ref result.divergence.inherited tolerance.inherited fun extra =>
    m!"The entered scope has the following unintended parts:{listed extra}"

-- Logs how restoring the scopes there were went, on the current ref.
def InScopeResult.logRestoring {α} (result : InScopeResult α) : CommandElabM Unit := do
  let ref ← getRef
  let { failedEnds, directives := dirs, .. } := result.restoring
  let added := result.restoredDivergences.flatMap (·.2.added)
  for failure in failedEnds do logWarning failure.toMessageData
  for (command, joined) in dirs.coalesce do
    let source := m!"[DRAFT] This is from restoring the scope, for{indentD command}"
    for dir in joined do
      for msg in dir.messages do (msg.note source).relogAt ref
    let effects := joined.toArray.flatMap (·.effect)
    logExtra ref (effects.filter added.contains) {} fun extra =>
      m!"{alsoToMessageData command extra}{MessageData.note source}"
  for (element, divergence) in result.restoredDivergences do
    let source := m!"[DRAFT] This is from restoring {element.toMessageData}"
    let note := .note source
    for change in (.enter element.header :: divergence.missing.toList).eraseDups do
      if let some failure := dirs.failure? change then logFailure ref failure (source? := source)
    for (_, msg, severity) in ({} : Locations).differences dirs divergence .exact do
      logAt ref m!"{msg}{note}" severity
    logExtra ref divergence.inherited {} fun extra =>
      m!"The scope stack is restored but for the following, which cannot be removed by ending \
        scopes:{listed extra}{note}"

end ImportGraph.Splice.Scope
