/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Lean.Syntax
public meta import ImportGraph.Lean.Name
public meta import ImportGraph.Lean.Message
public meta import ImportGraph.Lean.Scope
public meta import ImportGraph.Splice.Scope.Modify
public meta import ImportGraph.Splice.Scope.Capsule.Capture.Core
public meta import ImportGraph.Splice.Scope.Capsule.Syntax.Core
public meta import ImportGraph.Splice.Scope.Capsule.SectionStack
public meta import Lean.Elab.BuiltinCommand
public import ImportGraph.Splice.Scope.Capsule.Parser
public meta import Lean.Meta.Tactic.TryThis
public meta import Lean.Elab.Declaration
public meta import ImportGraph.Util.Diff.Basic

/-!
# Scope manipulation tools

This module provides utilities for fully capturing the effectful parts of the current scope
(namespaces, open declarations, options, etc.) and transporting it between modules. Specifically,
it provides `#scope`, which reifies the semantically-relevant parts of the current scope into
portable syntax capturing the current scope that may be moved between files.

This is not intended to capture `section` behavior, nor is it intended to be used for user-friendly
visibility into the current scope structure. The reified scope specification is primarily intended
to be easy to act on with metaprogramming automation. In this sense it is not trying to replace
`#where`.

## TODO

- `#scope? (<scope specification>)` for producing appropriate Lean commands to integrate the given
  full scope specification with the current scope
-/

/- Note: some declarations are marked `private` despite already living in private sections. These
should stay private or be carefully considered even if the API becomes public. -/


/-!
Here's the stuff we need:

`Scope` ↦ `ScopeCapsule` ↔ ScopeCapsule.Syntax

`ScopeCapsule` (and `List Scope`?) → `Syntax`

Things we want to do using a given ScopeCapsule:
- interaction with scope state:
  - immediately set the scope to provide it
    - revert to a starting scope state afterward?
  - immediately merge with the scope?
- interaction with syntax:
  - produce syntax such that elaborating that syntax changes the scope state to one which has a scope capsule that relates in some way to our given scope capsule
  - produce syntax which reverts to a previous scope (same task?)
  - report discrepancies on reified scope capsule?



-/

public meta section

open ImportGraph Lean Meta Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice Lean

/-! ## `ScopeCapsule` ↦ reified scope syntax -/



namespace Scope

section header

open Parser.Command

structure UnreifySectionHeaderResult where
  newSectionCmd? : Option (TSyntax ``Parser.Command.«section») := none
  unwantedPreexistingMods : ScopeCapsule.Section := {}

/--
Merges the section modifiers in `ScopeCapsule.Section` with the current scope's modifiers, and produces and elaborates syntax for an (endable) section if the current one needs modification.

Any modifiers that are not specified by `tgtMods` are retained and recorded in
`unwantedPreexistingMods`.
-/
def unreifySectionHeader (tgtMods : ScopeCapsule.Section)
    (sectionName? : Option Ident := none)
    : CommandElabM UnreifySectionHeaderResult := do
  let currentMods := (← getScope).captureSections
  if tgtMods == currentMods then
    return {}
  else
    let new := tgtMods \ currentMods
    let newSectionCmd? ←
      if let some newSectionHeader ← new.toSyntax? then
        let sectionName? := sectionName?.bind (fun id => if id.getId.isAnonymous then none else id)
        let cmd ← `(«section»| $newSectionHeader:sectionHeader section $[$sectionName?]?)
        elabCommand cmd
        pure <| some cmd
      else
        pure none
    return { newSectionCmd?, unwantedPreexistingMods := currentMods \ tgtMods }

end header

section openDecls

section openScoped

-- TODO: move

/-- `current.minus without` yields a `NameSet` containing the elements of `current` not present in
`without`. -/
@[inline] private def _root_.Lean.NameSet.minus (current without : NameSet) : NameSet :=
  if without.isEmpty then current else current.filter (!without.contains ·)

/-- The active scopes in scoped env extensions that are *not* implied by the current namespace and
open decls (as determined by the active scopes in a reference environment extension). These extra
active scopes are typically produced by `open scoped`. -/
def _root_.Lean.Elab.Command.extraActiveScopes : CommandElabM NameSet :=
  return (← getEnv).extraActiveScopes (← getCurrNamespace) (← getOpenDecls)



end openScoped

end openDecls

section setOption

-- /-- Overwrites the current options with those given in the `set_options ...` syntax. Elaborates
-- the option values normally, populating the infotrees for hovers. -/
-- def unreifySetOptions : TSyntax ``reifiedSetOptionsStx → CommandElabM Unit
--   | `(reifiedSetOptionsStx| set_options $keyVals:reifiedOptionKeyValue,*) => do
--   for keyVal in keyVals.getElems do
--     let `(reifiedOptionKeyValue| $id $val) := keyVal | throwUnsupportedSyntax
--     -- Note that `elabSetOption` adds to the current options.
--     let (opts, _) ← Elab.elabSetOption id val
--     modifyScope fun s => { s with opts }
--   | _ => throwUnsupportedSyntax

end setOption

section variables

-- /-- Elaborates the `variable`, `include`, and `omit` syntax in the reified variable syntax. Does
-- *not* reset the scopes first. -/
-- def unreifyVariables : TSyntax ``reifiedVariableStx → CommandElabM Unit
--   | `(reifiedVariableStx| $vars $[$included]? $[$omitted]?) => do
--       elabVariable vars
--       -- Note: we assume these are disjoint, and order of elaboration is irrelevant.
--       included.forM (elabInclude ·)
--       omitted.forM (elabOmit ·)
--   | _ => throwUnsupportedSyntax

end variables



-- TODO: restore via `ScopeCapsule.set` (see `Capsule/Modify.lean`). The parsing half is now
-- `ScopeCapsule.ofSyntax?`.
-- /-- Resets the scopes, then creates the scope described in the syntactic scope specification. By
-- default, this resets scoped environment extensions by reconstructing their initial state from
-- imported entries, but does *not* clear the exported entries. See `ScopedEnvExtension.ResetTo` for
-- other possibilities. -/
-- def unreifyScope (stx : TSyntax ``scopeStx)
--     (resetEnvExtensionsTo : ScopedEnvExtension.ResetTo := .initialState) :
--     CommandElabM Unit :=
--   match stx with
--   | `(scopeStx| $[$sectionHeader section]?
--       $[$universeStx:universe]?
--       $[$namespaceStx:namespace]?
--       $[open $openDecls:reifiedOpenDecl*]?
--       $[$openScoped:reifiedOpenScopedStx]?
--       $[$setOptions:reifiedSetOptionsStx]?
--       $[$vars]?) => do
--     resetScopes resetEnvExtensionsTo
--     sectionHeader.forM unreifySectionHeader
--     universeStx.forM (elabUniverse ·)
--     namespaceStx.forM (elabNamespace ·)
--     openDecls.forM unreifyOpenDecls
--     openScoped.forM unreifyOpenScoped
--     setOptions.forM unreifySetOptions
--     vars.forM unreifyVariables
--   | _ => throwUnsupportedSyntax

/-- Reifies aspects of the current scope into a `scopeStx` scope specification. See `scopeStx`. -/
@[inline] def reifyScope : CommandElabM (TSyntax ``scopeStx) := do
  ((← getScope).capture (← getEnv).activeScopes).toSyntax

open Scope

structure UnreifyOpenResult where
  newOpenCmds : Array (TSyntax ``Parser.Command.open) := #[]
  unwantedPreexistingOpens : List OpenDecl := []
  unintendedNewOpens : Array (OpenDecl × List OpenDecl) := #[]
  failedOpens : Array (OpenDecl × MessageData) := #[]

/-- Unreify the reified `open` syntax. This is both effectful in the sense that it actually opens the scopes it successfully opens, and returns (unthrown and unlogged) errors and messages. -/
def unreifyOpens (tgtOpenDecls : List OpenDecl) : CommandElabM UnreifyOpenResult := do
  let mut failedOpens := #[]
  let mut newOpenArgs := #[]
  let mut newOpens : Array (OpenDecl × List OpenDecl) := #[]
  let startingOpens ← getOpenDecls
  -- Open the oldest first.
  for tgtOpen in tgtOpenDecls.reverse do
    if (← getOpenDecls).contains tgtOpen then
      continue
    let some declStx ← tgtOpen.toRawSyntax? | do
      failedOpens := failedOpens.push (tgtOpen, m!"cannot be written as `open` syntax")
      continue
    let s ← get
    let (openDecls, msgs) ← do
      try
        withNewMessages <| elabOpenDecl declStx
      catch ex =>
        failedOpens := failedOpens.push (tgtOpen, ex.toMessageData)
        set s
        continue
    unless msgs.isEmpty do
      for msg in msgs.reportedPlusUnreported do
        failedOpens := failedOpens.push (tgtOpen, msg.data)
      set s
      continue
    newOpenArgs := newOpenArgs.push declStx
    newOpens := newOpens.push (tgtOpen, openDecls)
  -- Get the open declarations that were not intended and were not already open.
  let unintendedNewOpens := newOpens.filterMap fun (tgtOpen, opens) =>
    let opens := opens.filter fun o => !tgtOpenDecls.contains o && !startingOpens.contains o
    if opens.isEmpty then none else some (tgtOpen, opens)
  -- Collate consecutive `ident` open args into single `open $id:ident*` commands
  -- TODO: should any others get this treatment?
  let (newOpenCmds, ids) ←
    newOpenArgs.foldlM (init := (#[], #[])) fun (cmds, ids) arg => do
      if let `($id:ident) := arg then
        pure (cmds, ids.push id)
      else
        let cmds ← if ids.isEmpty then pure cmds else
          pure <| cmds.push <|← `(Parser.Command.open| open $ids*)
        let cmds := cmds.push <|← `(Parser.Command.open| open $arg)
        pure (cmds, #[])
  let newOpenCmds ← if ids.isEmpty then pure newOpenCmds else
    pure <| newOpenCmds.push <|← `(Parser.Command.open| open $ids*)
  return {
    newOpenCmds, unintendedNewOpens, failedOpens
    unwantedPreexistingOpens := startingOpens.filter (!tgtOpenDecls.contains ·) }

structure UnreifyOpenScopedResult where
  /-- A single `open scoped $id*`, if any scopes were newly opened. -/
  newOpenScopedCmd? : Option (TSyntax ``Parser.Command.open) := none
  unwantedPreexistingOpenScopeds : NameSet := {}
  unintendedNewOpenScopeds : Array (Name × NameSet) := #[]
  failedOpenScopeds : Array (Name × MessageData) := #[]

def unreifyOpenScopeds (tgtScopes : NameSet) : CommandElabM UnreifyOpenScopedResult := do
  let startingOpenScopes := (← getEnv).activeScopes
  let startingExtraScopes := (← getEnv).extraActiveScopes (← getCurrNamespace) (← getOpenDecls)
  let mut newOpenScopedArgs := #[]
  let mut failedOpenScopeds := #[]
  let mut newOpenScopes : Array (Name × NameSet) := #[]
  for tgtScope in tgtScopes do
    let currentOpenScopes := (← getEnv).activeScopes
    if currentOpenScopes.contains tgtScope then
      continue
    let id := mkIdent tgtScope
    let s ← get
    let msgs ← do
      try
        (·.2) <$> (withNewMessages <| elabOpenDecl <|← `(Parser.Command.openDecl| scoped $id:ident))
      catch ex =>
        failedOpenScopeds := failedOpenScopeds.push (tgtScope, ex.toMessageData)
        set s
        continue
    unless msgs.isEmpty do
      for msg in msgs.reportedPlusUnreported do
        failedOpenScopeds := failedOpenScopeds.push (tgtScope, msg.data)
      set s
      continue
    newOpenScopes := newOpenScopes.push (tgtScope, (← getEnv).activeScopes \ currentOpenScopes)
    newOpenScopedArgs := newOpenScopedArgs.push id
  -- Get the open scopes that were not intended and were not already open.
  let unintendedNewOpenScopeds := newOpenScopes.filterMap fun (tgtScope, opens) =>
    let opens := opens.filter fun o => !tgtScopes.contains o && !startingOpenScopes.contains o
    if opens.isEmpty then none else some (tgtScope, opens)
  let newOpenScopedCmd? ← if newOpenScopedArgs.isEmpty then pure none else
    some <$> `(Parser.Command.open| open scoped $newOpenScopedArgs*)
  return {
    newOpenScopedCmd?, unintendedNewOpenScopeds, failedOpenScopeds
    unwantedPreexistingOpenScopeds := startingExtraScopes \ tgtScopes }

elab "#show_scopes" : command => do
  logInfo m!"{← getScopes}"

namespace F.A

section A

#show_scopes

/-
There are two approaches, which really would be resolved if we had good indexing/reffing.
Basically, we can unreify just the ScopeCapsule into surface syntax, or we can unreify the
reified scope capsule syntax.

Because we can convert back and forth between scope capsule and scope capsule syntax, technically we can just convert to syntax and back.

If we had good reffing or indexing with operations that respected it, maybe we could directly talk
about `Venn`s instead of `unwantedPreexisting*`.



-/

structure UnreifyUniversesResult where
  universeCmd? : Option (TSyntax ``Parser.Command.universe)
  unwantedPreexistingUniverses : List Name
  /-- If the universes have a new relative order, `some newOrder`. -/
  newOrder? : Option (List Name)

def unreifyUniverses (tgtLevelNames : List Name)
    : CommandElabM UnreifyUniversesResult := do
  let currentUniverses := (← getScope).levelNames
  -- TODO: fix + report
  let newUniverses := tgtLevelNames.filter (!currentUniverses.contains ·)
  let universeCmd? ←
    if newUniverses.isEmpty then pure none else
      let cmd ←
        `(Parser.Command.universe| universe $(← newUniverses.toArray.reverse.mapM mkIdentFromRef)*)
      elabCommand cmd
      pure <| some cmd
  -- TODO: `none` when there are no new universes; compute the unwanted preexisting universes and
  -- the new relative order.
  let newOrder? := if tgtLevelNames.isEmpty then none else
    let newOrder := (newUniverses ++ currentUniverses).filter tgtLevelNames.contains
    if newOrder == tgtLevelNames then none else some newOrder
  return {
    universeCmd?
    newOrder?
    unwantedPreexistingUniverses := currentUniverses.filter (!tgtLevelNames.contains ·) }

structure UnreifyNamespaceResult where
  endCmds : Array (TSyntax ``Parser.Command.end) := #[]
  namespaceCmd? : Option Command := none -- TODO: we know it's a `namespace` command

def unreifyNamespace (ns : Name)
    : CommandElabM UnreifyNamespaceResult := do
  -- Hypothetically we could also end until scopes, universes, vars are correct.
  -- Also hypothetically we could modify the declarations...
  let (endCmds, namespaceCmd?) ← endAndEnterNsCmds ns (← getScopes)
  endCmds.forM elabCommand
  if let some namespaceCmd := namespaceCmd? then
    elabCommand namespaceCmd
  return { endCmds, namespaceCmd? }

structure UnreifyVariableResult where
  variableCmd? : Option (TSyntax ``Parser.Command.variable) := none
  includeCmd? : Option (TSyntax ``Parser.Command.include) := none
  omitCmd? : Option (TSyntax ``Parser.Command.omit) := none
  unwantedPreexistingVariables : Array ScopeCapsule.Var := #[]
  /-- If the variables have a new relative order, `some newOrder`. -/
  newOrder? : Option (Array ScopeCapsule.Var) := none
  -- TODO: unwanted preexisting includes/omits

/--
Adds the variables in `tgtVars` which are not already present in the current scope, then
`include`s and `omit`s variables as `tgtVars` specifies. Produces and elaborates the corresponding
`variable`, `include` and `omit` commands.

Variables in the current scope that are not in `tgtVars` are retained and recorded in
`unwantedPreexistingVariables`.
-/
def unreifyVariables (tgtVars : Array ScopeCapsule.Var) : CommandElabM UnreifyVariableResult := do
  let currentVars := (← getScope).toVars
  let variableCmd? ← ScopeCapsule.Var.toVariableSyntax? <|
    tgtVars.filter fun v => !currentVars.any v.intrinsicEq
  -- TODO: elaborate one by one behind the scenes here, and catch/report errors
  variableCmd?.forM (elabCommand ·)
  -- Every target variable is now present; those not present with the right `include`/`omit` status
  -- (`==`) still need `include` or `omit`.
  -- TODO: when a name is shadowed, `include` resolves it to the first variable with that name, and
  -- `omit` to all of them, so these may not act on the intended variable.
  let vars := (← getScope).toVars
  -- TODO: not sure about this `BEq` instance. Maybe spelling it out would be better.
  -- And/or maybe partititioning up front might be better to avoid any weirdness
  let unsettled := tgtVars.filter (!vars.contains ·)
  let includeCmd? ← ScopeCapsule.Var.toRawIncludeSyntax? unsettled
  includeCmd?.forM (elabCommand ·)
  let omitCmd? ← ScopeCapsule.Var.toRawOmitSyntax? unsettled
  omitCmd?.forM (elabCommand ·)
  let newOrder := vars.filter fun v => tgtVars.any v.intrinsicEq
  return {
    variableCmd?, includeCmd?, omitCmd?
    newOrder? := if newOrder.isEqv tgtVars (·.intrinsicEq ·) then none else some newOrder
    unwantedPreexistingVariables := currentVars.filter fun v => !tgtVars.any v.intrinsicEq }

structure UnreifySetOptionResult where
  setOptionCmds : Array (TSyntax ``Parser.Command.set_option) := #[]
  unwantedPreexistingOpts : Options := {}
  failedSetOptions : Array (Name × DataValue × MessageData) := #[]

/--
Sets each option in `tgtOpts` whose value in the current scope differs, producing and elaborating a
`set_option` command for each. Failures (e.g. unknown options, or values which cannot be written
as `set_option` syntax) are recorded in `failedSetOptions` rather than thrown or logged.

User options in the current scope which are not in `tgtOpts` are retained and recorded in
`unwantedPreexistingOpts`.
-/
def unreifySetOptions (tgtOpts : Options) : CommandElabM UnreifySetOptionResult := do
  let currentOpts := (← getScope).opts
  let mut setOptionCmds := #[]
  let mut failedSetOptions := #[]
  for (key, val) in tgtOpts do
    if currentOpts.find? key == some val then continue
    let some valStx := val.toOptionValueSyntax? | do
      failedSetOptions := failedSetOptions.push
        (key, val, m!"value `{val}` cannot be written as `set_option` syntax")
      continue
    let cmd ← `(Parser.Command.set_option| set_option $(← mkIdentFromRef key) $valStx)
    let s ← get
    -- Just elaborate to get all the current validation, even though we could manipulate the
    -- options directly.
    -- `elabCommand` logs exceptions rather than throwing them, so we inspect the new messages.
    -- Warnings (e.g. deprecation) do not prevent the option from being set, so we keep them.
    let (_, msgs) ← withNewMessages <| elabCommand cmd
    if msgs.hasErrors then
      for msg in msgs.reportedPlusUnreported do
        if msg.severity matches .error then
          failedSetOptions := failedSetOptions.push (key, val, msg.data)
      set s
      continue
    setOptionCmds := setOptionCmds.push cmd
  let unwantedPreexistingOpts : Options := Id.run do
    let mut opts := {}
    for (key, val) in currentOpts.toUserOptions do
      -- `contains` is enough since we will have overwritten it
      unless tgtOpts.contains key do
        opts := opts.insert key val
    return opts
  return { setOptionCmds, unwantedPreexistingOpts, failedSetOptions }

structure UnreifyScopeResult where
  namespaceResult : UnreifyNamespaceResult
  sectionModsResult : UnreifySectionHeaderResult
  universesResult : UnreifyUniversesResult
  opensResult : UnreifyOpenResult
  openScopedsResult : UnreifyOpenScopedResult
  setOptionResult : UnreifySetOptionResult
  variableResult : UnreifyVariableResult

def unreifyScope (tgt : ScopeCapsule) : CommandElabM UnreifyScopeResult := do
  -- Must be first: pops scopes
  let namespaceResult ← unreifyNamespace tgt.currNamespace
  let sectionModsResult ← unreifySectionHeader tgt.toSection
  let universesResult ← unreifyUniverses tgt.levelNames
  let opensResult ← unreifyOpens tgt.openDecls
  let openScopedsResult ← unreifyOpenScopeds tgt.extraActiveScopes
  -- TODO: log result info
  -- Technically this might influence variable elaboration. Ideally we'd figure out which were
  -- active for which variables.
  let setOptionResult ← unreifySetOptions tgt.userOpts
  let variableResult ← unreifyVariables tgt.vars
  return {
    namespaceResult, sectionModsResult, universesResult, opensResult, openScopedsResult
    setOptionResult, variableResult }

def unreifyScopeStx (stx : TSyntax ``scopeStx) : CommandElabM UnreifyScopeResult := do
  let some tgt := ScopeCapsule.ofSyntax? stx | throwUnsupportedSyntax
  unreifyScope tgt

/-- The commands produce -/
def UnreifyScopeResult.commands (r : UnreifyScopeResult) : Array Command := Id.run do
  let mut cmds : Array Command := r.namespaceResult.endCmds
  if let some cmd := r.namespaceResult.namespaceCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.sectionModsResult.newSectionCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.universesResult.universeCmd? then
    cmds := cmds.push cmd
  cmds := cmds ++ r.opensResult.newOpenCmds
  if let some cmd := r.openScopedsResult.newOpenScopedCmd? then
    cmds := cmds.push cmd
  cmds := cmds ++ r.setOptionResult.setOptionCmds
  if let some cmd := r.variableResult.variableCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.variableResult.includeCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.variableResult.omitCmd? then
    cmds := cmds.push cmd
  return cmds

-- TODO: unwanted preexisting parts are not in `stx`, so have no ref there.
def UnreifyScopeResult.logAt (r : UnreifyScopeResult) (stx : TSyntax ``scopeStx) :
    CommandElabM Unit := do
  let `(scopeStx| $[$_ section]? $[universe $_*]? $[namespace $_]? $[$opens]? $[$openScoped]?
      $[$setOptions]? $[$_]?) := stx | throwUnsupportedSyntax
  let openRef (o : OpenDecl) : Syntax :=
    ((opens.bind o.findSyntax?).map (·.raw)).getD stx
  let scopeRef (scope : Name) : Syntax :=
    ((openScoped.bind (Lean.OpenDecl.findScopeSyntax? scope)).map (·.raw)).getD stx
  let optRef (key : Name) : Syntax :=
    ((setOptions.bind (Lean.Options.findKeySyntax? key)).map (·.raw)).getD stx
  for (o, msg) in r.opensResult.failedOpens do
    logErrorAt (openRef o) msg
  for (o, new) in r.opensResult.unintendedNewOpens do
    logWarningAt (openRef o) m!"This also opened {new}"
  for (scope, msg) in r.openScopedsResult.failedOpenScopeds do
    logErrorAt (scopeRef scope) msg
  for (scope, new) in r.openScopedsResult.unintendedNewOpenScopeds do
    logWarningAt (scopeRef scope) m!"This also activated scopes {new.toList}"
  for (key, _, msg) in r.setOptionResult.failedSetOptions do
    logErrorAt (optRef key) msg

open Diff in
/-- Unreifies the scope, evaluates `x`, then restores the saved starting scope. Returns
`(a, { initial, final : UnreifyScopeResult })`, where `a` is the value produced by `x`, `initial`
is the result of unreifying `scopeStx` and `final` is the result of restoring the initial scope. -/
def withUnreifyingScope (x : CommandElabM α) (scopeStx : TSyntax ``scopeStx)
    : CommandElabM (α × Transition UnreifyScopeResult) := do
  let startingScope := (← getScope).capture (← getEnv).activeScopes
  -- Initial unreification pre-`x`
  let initial ← unreifyScopeStx scopeStx
  let a ← x
  -- restore starting scope
  let final ← unreifyScope startingScope
  return (a, { initial, final })

open Diff in
/-- Unreifies the scope, evaluates `x`, then restores the saved starting scope. Returns
`{ initial, final : UnreifyScopeResult }`, where `initial` is the result of unreifying `scopeStx`
and `final` is the result of restoring the initial scope. -/
@[inline] def withUnreifyingScope' (x : CommandElabM Unit) (scopeStx : TSyntax ``scopeStx)
    : CommandElabM (Transition UnreifyScopeResult) := do
  (·.2) <$> withUnreifyingScope x scopeStx

public section

/--
`#scope` reifies the current scope into syntax so that it can be transported into another file,
e.g. along with a following declaration that depends on this scope. (No use of `in` is needed.)

Copy-pasting `#scope <scope specification>` into another file, then changing `#scope` to `#scope!`,
will have the effect of resetting the scope to the given scope specification at that point. This
allows quickly jumping back and forth between different states.

`#scope` will log a try-this suggestion suggesting reified syntax that matches the current scope,
or else remain silent. If the reified scope syntax no longer matches the current scope, `#scope`
suggests an updated replacement.

NOTE: `#scope` is currently in development. Soon, `#scope?` will provide more
features for suggesting new ordinary scope syntax to merge the two scopes.
-/
syntax "#scope" (ppLine scopeStx)? (ppDedent(ppLine "in" ppLine command))? : command

elab_rules : command
| `(#scope%$tk $[in%$inTk $cmd]?) => do
  let stx ← `(command| #scope%$tk $(← reifyScope))
  -- Note: we use `getRef` to expand the range on which the code action works.
  liftCoreM <| Tactic.TryThis.addSuggestion tk stx
| `(#scope%$tk $scopeStx $[in%$inTk $cmd]?) => do
  let scopeStx' ← withRef scopeStx reifyScope
  unless scopeStx.raw.structEq scopeStx' do
    let stx ← `(command| #scope%$tk $scopeStx')
    let ref := mkNullNode #[tk, scopeStx]
    liftCoreM <| Meta.Tactic.TryThis.addSuggestion ref (origSpan? := ref) stx
      (diffGranularity := .word)

with_scope
  public meta section
  namespace ImportGraph.Splice.Scope.F.A
  open @ImportGraph @Lean @ImportGraph.Lean @Lean.Meta @ImportGraph.Lean.Elab @Lean.Elab
    @Lean.Elab.Command @ImportGraph.Lean.Elab.Command @Lean.Meta.Command @ImportGraph.Splice
    @ImportGraph.Splice.Lean @ImportGraph.Splice.Scope @ImportGraph.Lean.Elab.Command.Scope
    @Lean.Elab.Command.Scope
in
example : True :=
  trivial



/--
`#scope!` resets the current scope to the scope specification given afterwards. This includes
resetting all scoped environment extensions to their initial states, as constructed at the top of
the file.

`#scope` will suggest modifying the following scope specification to the current scope.

Note that while this does manage to preserve the exported entries for downstream files, any new
scoped entries created in this file will not be activatable after `#scope!`, even though they will
still be accessible in downstream files (if not local).
-/
syntax "#scope!" (&" new" <|> (ppLine scopeStx))? : command

elab_rules : command
| `(#scope!) => do
  let h ← liftCoreM <| MessageData.hint "You can also reset the scope using"
    #[← `(command| #scope! new)]
  logWarning m!"Expected a scope specification generated by `#scope`.{h}"
| `(#scope! new) => resetScopes
-- TODO: restore once `unreifyScope` is restored via `ScopeCapsule.set`.
-- | `(#scope! $scopeStx:scopeStx) => unreifyScope scopeStx

end
end Scope

end Splice
end ImportGraph
end

variable (x : Nat)
open scoped Std

universe u v

structure OpenDeclRef where
  openDecl : OpenDecl
  ref? : Option Syntax -- TODO: TSyntax depending on the kind of OpenDecl?

open ImportGraph Lean Elab
#scope

  universe u v
  open @ImportGraph @Lean @ImportGraph.Lean @Lean.Elab
  open scoped @Std
  variable (x : Nat)
