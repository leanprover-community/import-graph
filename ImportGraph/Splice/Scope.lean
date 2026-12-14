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

-- Elaborates `cmd`, returning `some cmd` if it logged no errors, along with the messages it logged.
-- Those messages are left out of the log, to be reported from the result. If there is an error,
-- the state is restored. (`elabCommand` logs errors rather than throwing them.)
private def elabCommandCollecting {k} (cmd : TSyntax k) :
    CommandElabM (Option (TSyntax k) × Array (MessageSeverity × MessageData)) := do
  let s ← get
  let (_, msgs) ← withNewMessages <| elabCommand cmd
  let msgs := msgs.reportedPlusUnreported.toArray.map fun msg => (msg.severity, msg.data)
  if msgs.any (·.1 matches .error) then
    set s
    return (none, msgs)
  modify ({ · with messages := s.messages })
  return (some cmd, msgs)

private def elabCommandCollecting? {k} (cmd? : Option (TSyntax k)) :
    CommandElabM (Option (TSyntax k) × Array (MessageSeverity × MessageData)) :=
  match cmd? with
  | some cmd => elabCommandCollecting cmd
  | none => return (none, #[])

section header

open Parser.Command

structure UnreifySectionHeaderResult where
  newSectionCmd? : Option (TSyntax ``Parser.Command.«section») := none
  unwantedPreexistingMods : ScopeCapsule.Section := {}
  msgs : Array (MessageSeverity × MessageData) := #[]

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
  let unwantedPreexistingMods := currentMods \ tgtMods
  let some newSectionHeader ← (tgtMods \ currentMods).toSyntax? | return { unwantedPreexistingMods }
  let sectionName? := sectionName?.bind (fun id => if id.getId.isAnonymous then none else id)
  let (newSectionCmd?, msgs) ← elabCommandCollecting <|←
    `(«section»| $newSectionHeader:sectionHeader section $[$sectionName?]?)
  return { newSectionCmd?, unwantedPreexistingMods, msgs }

end header

section openDecls

section openScoped

-- TODO: move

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

-- Runs `f` on the suffixes of `n`, shortest first, and returns the first `some`.
-- E.g. for `a.b.c`, tries `c`, then `b.c`, then `a.b.c`.
private def Lean.Name.findSomeSuffixM? {m} [Monad m] (n : Name) (f : Name → m (Option α)) :
    m (Option α) := do
  let mut suffix := Name.anonymous
  for cmpt in n.componentsRev do
    suffix := cmpt ++ suffix
    if let some a ← f suffix then return some a
  return none

inductive UnreifyOpenDeclResult where
  -- `msgs` are the (non-error) messages, e.g. deprecation warnings, from opening.
  | opened (stx : TSyntax ``Parser.Command.openDecl) (newOpenDecls : List OpenDecl)
    (msgs : Array (MessageSeverity × MessageData))
  | alreadyOpen
  | unknownNamespace (ns : Name)
  -- No `open` syntax produces this `OpenDecl`.
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.openDecl)
    (msgs : Array (MessageSeverity × MessageData))
  -- Even `_root_.ns` did not open exactly this `OpenDecl` plus allowed ones.
  | unexpectedOpens (stx : TSyntax ``Parser.Command.openDecl) (newOpenDecls : List OpenDecl)

-- Opening `o` may also open `OpenDecl`s satisfying `alsoAllowed`, or ones which are already open.
def unreifyOpenDecl (o : OpenDecl) (alsoAllowed : OpenDecl → Bool := fun _ => false) :
    CommandElabM UnreifyOpenDeclResult := do
  let startingOpens ← getOpenDecls
  if startingOpens.contains o then return .alreadyOpen
  -- The namespace `open` must resolve to produce `o`. `open ns (x)` and `open ns renaming x → id`
  -- record `.explicit id ns.x`, so there must be such an `ns`.
  let ns ← match o with
    | .simple ns _ => pure ns
    | .explicit _ (.str ns _) => if ns.isAnonymous then return .inexpressible else pure ns
    | .explicit .. => return .inexpressible
  unless (← getEnv).isNamespace ns do
    return .unknownNamespace ns
  let s ← get
  -- Leaves the state as it was unless the result is `.opened`.
  let tryOpeningVia (nsCandidate : Name) : CommandElabM UnreifyOpenDeclResult := do
    match ← elabOpenDeclStx (← o.toRawSyntax <|← mkIdentFromRef nsCandidate) with
    | res@(.opened stx newOpenDecls _) =>
      let isAllowed := newOpenDecls.contains o &&
        newOpenDecls.all fun d => d == o || alsoAllowed d || startingOpens.contains d
      if isAllowed then
        return res
      else
        set s; return .unexpectedOpens stx newOpenDecls
    | res => return res
  let opensSuccessfully? (nsCandidate : Name) := do
    let res ← tryOpeningVia nsCandidate
    return if res matches .opened .. then some res else none
  if let some res ← ns.findSomeSuffixM? opensSuccessfully? then return res
  -- `_root_.ns` resolves to exactly `ns`, so we report whatever happens with it.
  tryOpeningVia (rootNamespace ++ ns)
where
  /-- Elaborates -/
  elabOpenDeclStx (stx : TSyntax ``Parser.Command.openDecl) :
      CommandElabM UnreifyOpenDeclResult := do
    let numStartingOpens := (← getOpenDecls).length
    match ← elabCommandCollecting (← `(Parser.Command.open| open $stx)) with
    | (none, msgs) => return .elabFailed stx msgs
    | (some _, msgs) =>
      -- `open` adds the new open declarations to the front.
      let openDecls ← getOpenDecls
      return .opened stx (openDecls.take (openDecls.length - numStartingOpens)) msgs

structure UnreifyOpenResult where
  newOpenCmds : Array (TSyntax ``Parser.Command.open) := #[]
  -- In the order in which they were unreified (oldest first).
  results : Array (OpenDecl × UnreifyOpenDeclResult) := #[]
  unwantedPreexistingOpens : List OpenDecl := []

/-- Unreify the reified `open` syntax. This is both effectful in the sense that it actually opens the scopes it successfully opens, and returns (unthrown and unlogged) errors and messages. -/
def unreifyOpens (tgtOpenDecls : List OpenDecl) : CommandElabM UnreifyOpenResult := do
  let startingOpens ← getOpenDecls
  -- Open the oldest first. Opening one target may also open others, which are then already open.
  let results ← tgtOpenDecls.toArray.reverse.mapM fun openDecl =>
    return (openDecl, ← unreifyOpenDecl openDecl tgtOpenDecls.contains)
  let mut newOpenCmds : Array (TSyntax ``Parser.Command.open) := #[]
  for (_, arg) in results do
    let .opened arg _ _ := arg | continue
    -- Merge consecutive plain `open`s into one `open $ids*`, which elaborates the same way. Other
    -- forms take only one namespace, so cannot be merged.
    if let `(Parser.Command.openDecl| $nss:ident*) := arg then
      if let some prev := newOpenCmds.back? then
        if let `(Parser.Command.open| open $ids:ident*) := prev then
          newOpenCmds := newOpenCmds.pop.push (← `(Parser.Command.open| open $(ids ++ nss)*))
          continue
    newOpenCmds := newOpenCmds.push (← `(Parser.Command.open| open $arg))
  return {
    newOpenCmds, results
    unwantedPreexistingOpens := startingOpens.filter (!tgtOpenDecls.contains ·) }

inductive UnreifyActiveScopeResult where
  -- `msgs` are the (non-error) messages from activating.
  | activated (id : Ident) (newScopes : NameSet) (msgs : Array (MessageSeverity × MessageData))
  | alreadyActive
  | unknownNamespace (ns : Name)
  | elabFailed (id : Ident) (msgs : Array (MessageSeverity × MessageData))
  -- Even `_root_.scope` did not activate exactly this scope plus allowed ones.
  | unexpectedScopes (id : Ident) (newScopes : NameSet)

-- Activating `scope` may also activate scopes satisfying `alsoAllowed`.
def unreifyActiveScope (scope : Name) (alsoAllowed : Name → Bool := fun _ => false) :
    CommandElabM UnreifyActiveScopeResult := do
  if (← getEnv).activeScopes.contains scope then return .alreadyActive
  unless (← getEnv).isNamespace scope do
    return .unknownNamespace scope
  let s ← get
  -- Leaves the state as it was unless the result is `.activated`.
  let tryActivating (scopeCandidate : Name) : CommandElabM UnreifyActiveScopeResult := do
    match ← elabOpenScoped (← mkIdentFromRef scopeCandidate) with
    | .activated id newScopes msgs =>
      let isAllowed := newScopes.contains scope &&
        newScopes.all fun n => n == scope || alsoAllowed n
      if isAllowed then return .activated id newScopes msgs
      else
        set s
        return .unexpectedScopes id newScopes
    | res => return res
  let activatesSuccessfully? (scopeCandidate : Name) := do
    let res ← tryActivating scopeCandidate
    return if res matches .activated .. then some res else none
  if let some res ← scope.findSomeSuffixM? activatesSuccessfully? then return res
  -- `_root_.scope` resolves to exactly `scope`, so we report whatever happens with it.
  tryActivating (rootNamespace ++ scope)
where
  elabOpenScoped (id : Ident) : CommandElabM UnreifyActiveScopeResult := do
    let startingScopes := (← getEnv).activeScopes
    match ← elabCommandCollecting (← `(Parser.Command.open| open scoped $id:ident)) with
    | (none, msgs) => return .elabFailed id msgs
    | (some _, msgs) => return .activated id ((← getEnv).activeScopes \ startingScopes) msgs

structure UnreifyOpenScopedResult where
  /-- A single `open scoped $id*`, if any scopes were newly opened. -/
  newOpenScopedCmd? : Option (TSyntax ``Parser.Command.open) := none
  results : Array (Name × UnreifyActiveScopeResult) := #[]
  unwantedPreexistingOpenScopeds : NameSet := {}

def unreifyOpenScopeds (tgtScopes : NameSet) : CommandElabM UnreifyOpenScopedResult := do
  let startingExtraScopes := (← getEnv).extraActiveScopes (← getCurrNamespace) (← getOpenDecls)
  -- Activating one target may also activate others, which are then already active.
  let results ← tgtScopes.toArray.mapM fun scope =>
    (scope, ·) <$> unreifyActiveScope scope tgtScopes.contains
  let ids := results.filterMap fun
    | (_, .activated id _ _) => some id
    | _ => none
  let newOpenScopedCmd? ← if ids.isEmpty then pure none else
    some <$> `(Parser.Command.open| open scoped $ids*)
  return {
    newOpenScopedCmd?, results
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
  msgs : Array (MessageSeverity × MessageData) := #[]

def unreifyUniverses (tgtLevelNames : List Name)
    : CommandElabM UnreifyUniversesResult := do
  let currentUniverses := (← getScope).levelNames
  -- TODO: fix + report
  let newUniverses := tgtLevelNames.filter (!currentUniverses.contains ·)
  let (universeCmd?, msgs) ← elabCommandCollecting? <|←
    if newUniverses.isEmpty then pure none else
      some <$>
        `(Parser.Command.universe| universe $(← newUniverses.toArray.reverse.mapM mkIdentFromRef)*)
  -- TODO: `none` when there are no new universes; compute the unwanted preexisting universes and
  -- the new relative order.
  let newOrder? := if tgtLevelNames.isEmpty then none else
    let newOrder := (newUniverses ++ currentUniverses).filter tgtLevelNames.contains
    if newOrder == tgtLevelNames then none else some newOrder
  return {
    universeCmd?, newOrder?, msgs
    unwantedPreexistingUniverses := currentUniverses.filter (!tgtLevelNames.contains ·) }

structure UnreifyNamespaceResult where
  endCmds : Array (TSyntax ``Parser.Command.end) := #[]
  namespaceCmd? : Option Command := none -- TODO: we know it's a `namespace` command
  msgs : Array (MessageSeverity × MessageData) := #[]

def unreifyNamespace (ns : Name)
    : CommandElabM UnreifyNamespaceResult := do
  -- Hypothetically we could also end until scopes, universes, vars are correct.
  -- Also hypothetically we could modify the declarations...
  let (plannedEndCmds, namespaceCmd?) ← endAndEnterNsCmds ns (← getScopes)
  let mut endCmds := #[]
  let mut msgs := #[]
  for cmd in plannedEndCmds do
    let (cmd?, cmdMsgs) ← elabCommandCollecting cmd
    endCmds := endCmds ++ cmd?.toArray
    msgs := msgs ++ cmdMsgs
  let (namespaceCmd?, namespaceMsgs) ← elabCommandCollecting? namespaceCmd?
  return { endCmds, namespaceCmd?, msgs := msgs ++ namespaceMsgs }

inductive UnreifyVarResult where
  -- `msgs` are the (non-error) messages from adding the variable.
  | added (stx : TSyntax ``Parser.Command.variable) (msgs : Array (MessageSeverity × MessageData))
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.variable)
    (msgs : Array (MessageSeverity × MessageData))

-- Adds `v` to the current scope with its own `variable` command, ignoring its `include`/`omit`
-- status.
def _root_.ImportGraph.Splice.ScopeCapsule.Var.unreify (v : ScopeCapsule.Var) :
    CommandElabM UnreifyVarResult := do
  let some stx ← ScopeCapsule.Var.toVariableSyntax? #[v] | return .inexpressible
  match ← elabCommandCollecting stx with
  | (none, msgs) => return .elabFailed stx msgs
  | (some _, msgs) => return .added stx msgs

structure UnreifyVariableResult where
  variableCmd? : Option (TSyntax ``Parser.Command.variable) := none
  includeCmd? : Option (TSyntax ``Parser.Command.include) := none
  omitCmd? : Option (TSyntax ``Parser.Command.omit) := none
  -- One for each target variable not already present, in order.
  results : Array (ScopeCapsule.Var × UnreifyVarResult) := #[]
  -- Messages from `include`, `omit`, and (unexpected) failures of the combined `variable` command.
  msgs : Array (MessageSeverity × MessageData) := #[]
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
  let newVars := tgtVars.filter fun v => !currentVars.any v.intrinsicEq
  let s ← get
  -- Add the new variables one at a time behind the scenes, so that one which fails does not
  -- prevent the rest from being added. Later variables may depend on earlier ones.
  let results ← newVars.mapM fun v => return (v, ← v.unreify)
  let addedVars := results.filterMap fun
    | (v, .added ..) => some v
    | _ => none
  -- Then add those which succeeded with a single `variable` command, which coalesces binders where
  -- possible (so that e.g. `(x y : Nat)` stays as it is).
  set s
  let (variableCmd?, variableMsgs) ← elabCommandCollecting? <|←
    ScopeCapsule.Var.toVariableSyntax? addedVars
  -- Each variable's messages are in `results` already, so we only keep these if the combined command
  -- unexpectedly failed.
  let variableMsgs := if variableCmd?.isSome then #[] else variableMsgs
  -- The target variables which are present but do not have the right `include`/`omit` status (`==`)
  -- still need `include` or `omit`. Those which could not be added cannot be `include`d or
  -- `omit`ted.
  -- TODO: when a name is shadowed, `include` resolves it to the first variable with that name, and
  -- `omit` to all of them, so these may not act on the intended variable.
  let vars := (← getScope).toVars
  -- TODO: not sure about this `BEq` instance. Maybe spelling it out would be better.
  -- And/or maybe partititioning up front might be better to avoid any weirdness
  let unsettled := tgtVars.filter fun v => !vars.contains v && vars.any v.intrinsicEq
  let (includeCmd?, includeMsgs) ←
    elabCommandCollecting? <|← ScopeCapsule.Var.toRawIncludeSyntax? unsettled
  let (omitCmd?, omitMsgs) ← elabCommandCollecting? <|← ScopeCapsule.Var.toRawOmitSyntax? unsettled
  let newOrder := vars.filter fun v => tgtVars.any v.intrinsicEq
  return {
    variableCmd?, includeCmd?, omitCmd?, results, msgs := variableMsgs ++ includeMsgs ++ omitMsgs
    newOrder? := if newOrder.isEqv tgtVars (·.intrinsicEq ·) then none else some newOrder
    unwantedPreexistingVariables := currentVars.filter fun v => !tgtVars.any v.intrinsicEq }

inductive UnreifyOptionResult where
  -- `msgs` are the (non-error) messages, e.g. deprecation warnings, from setting the option.
  | set (stx : TSyntax ``Parser.Command.set_option) (msgs : Array (MessageSeverity × MessageData))
  | alreadySet
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.set_option)
    (msgs : Array (MessageSeverity × MessageData))

def unreifyOption (key : Name) (val : DataValue) : CommandElabM UnreifyOptionResult := do
  if (← getScope).opts.find? key == some val then return .alreadySet
  let some valStx := val.toOptionValueSyntax? | return .inexpressible
  let stx ← `(Parser.Command.set_option|
    set_option $(← mkIdentFromRef key) $(valStx.toAntiquotable))
  -- Just elaborate to get all the current validation, even though we could manipulate the
  -- options directly. Warnings do not prevent the option from being set.
  match ← elabCommandCollecting stx with
  | (none, msgs) => return .elabFailed stx msgs
  | (some _, msgs) => return .set stx msgs

structure UnreifySetOptionResult where
  setOptionCmds : Array (TSyntax ``Parser.Command.set_option) := #[]
  results : Array ((Name × DataValue) × UnreifyOptionResult) := #[]
  unwantedPreexistingOpts : Options := {}

/--
Sets each option in `tgtOpts` whose value in the current scope differs, producing and elaborating a
`set_option` command for each. Failures (e.g. unknown options, or values which cannot be written
as `set_option` syntax) are recorded in `results` rather than thrown or logged.

User options in the current scope which are not in `tgtOpts` are retained and recorded in
`unwantedPreexistingOpts`.
-/
def unreifySetOptions (tgtOpts : Options) : CommandElabM UnreifySetOptionResult := do
  let startingOpts := (← getScope).opts
  let mut results := #[]
  for (key, val) in tgtOpts do
    results := results.push ((key, val), ← unreifyOption key val)
  let setOptionCmds := results.filterMap fun
    | (_, .set stx _) => some stx
    | _ => none
  let unwantedPreexistingOpts : Options := Id.run do
    let mut opts := {}
    for (key, val) in startingOpts.toUserOptions do
      -- `contains` is enough since we will have overwritten it
      unless tgtOpts.contains key do
        opts := opts.insert key val
    return opts
  return { setOptionCmds, results, unwantedPreexistingOpts }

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
def UnreifyScopeResult.messages (r : UnreifyScopeResult) (stx : TSyntax ``scopeStx) :
    CommandElabM (Array (Syntax × MessageSeverity × MessageData)) := do
  let `(scopeStx| $[$sectionHeader section]? $[universe $us*]? $[namespace $ns]? $[$opens]?
      $[$openScoped]? $[$setOptions]? $[$vars]?) := stx | throwUnsupportedSyntax
  -- Messages from steps which we do not (yet) associate with particular syntax are placed on the
  -- corresponding clause, or else on `stx`.
  let atClause (clause? : Option Syntax) (stepMsgs : Array (MessageSeverity × MessageData)) :=
    stepMsgs.map fun (severity, msg) => (clause?.getD stx, severity, msg)
  let openRef (o : OpenDecl) : Syntax :=
    ((opens.bind o.findSyntax?).map (·.raw)).getD stx
  let scopeRef (scope : Name) : Syntax :=
    ((openScoped.bind (Lean.OpenDecl.findScopeSyntax? scope)).map (·.raw)).getD stx
  let optRef (key : Name) : Syntax :=
    ((setOptions.bind (Lean.Options.findKeySyntax? key)).map (·.raw)).getD stx
  let mut msgs := #[]
  msgs := msgs ++ atClause (ns.map (·.raw)) r.namespaceResult.msgs
  msgs := msgs ++ atClause (sectionHeader.map (·.raw)) r.sectionModsResult.msgs
  msgs := msgs ++ atClause (us.map fun us => mkNullNode (us.map (·.raw))) r.universesResult.msgs
  for (o, res) in r.opensResult.results do
    let ref := openRef o
    match res with
    | .unknownNamespace ns =>
      msgs := msgs.push (ref, .error, m!"Unknown namespace `{ns}`")
    | .inexpressible =>
      msgs := msgs.push (ref, .error, m!"Cannot be written as `open` syntax")
    | .elabFailed _ elabMsgs | .opened _ _ elabMsgs =>
      msgs := msgs ++ elabMsgs.map fun (severity, msg) => (ref, severity, msg)
    | .unexpectedOpens stx new =>
      msgs := msgs.push (ref, .warning, m!"`{stx}` also opens: {new}")
    | .alreadyOpen => pure ()
  for (scope, res) in r.openScopedsResult.results do
    let ref := scopeRef scope
    match res with
    | .unknownNamespace ns =>
      msgs := msgs.push (ref, .error, m!"Unknown namespace `{ns}`")
    | .elabFailed _ elabMsgs | .activated _ _ elabMsgs =>
      msgs := msgs ++ elabMsgs.map fun (severity, msg) => (ref, severity, msg)
    | .unexpectedScopes id new =>
      msgs := msgs.push (ref, .warning,
        m!"`open scoped {id}` also activates: {new.toList}")
    | .alreadyActive => pure ()
  for ((key, val), res) in r.setOptionResult.results do
    let ref := optRef key
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref, .error, m!"Value `{val}` cannot be written as `set_option` syntax")
    | .elabFailed _ optMsgs | .set _ optMsgs =>
      msgs := msgs ++ optMsgs.map fun (severity, msg) => (ref, severity, msg)
    | .alreadySet => pure ()
  for (v, res) in r.variableResult.results do
    -- The variable's own identifier if it has a position, else its binder, else the clause.
    let ref := [v.id?.map (·.2.raw), some v.srcDecl.raw].reduceOption.find? (·.getPos?.isSome)
      |>.getD ((vars.map (·.raw)).getD stx)
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref, .error, m!"Cannot be written as `variable` syntax")
    | .elabFailed _ varMsgs | .added _ varMsgs =>
      msgs := msgs ++ varMsgs.map fun (severity, msg) => (ref, severity, msg)
  msgs := msgs ++ atClause (vars.map (·.raw)) r.variableResult.msgs
  return msgs

def UnreifyScopeResult.logAt (r : UnreifyScopeResult) (stx : TSyntax ``scopeStx) :
    CommandElabM Unit := do
  for (ref, severity, msg) in ← r.messages stx do
    Lean.logAt ref msg severity

open Diff in
/-- Unreifies the scope, evaluates `x`, then restores the saved starting scope. Returns
`(a, { initial, final : UnreifyScopeResult })`, where `a` is the value produced by `x`, `initial`
is the result of unreifying `scopeStx` and `final` is the result of restoring the initial scope. -/
def withUnreifyingScope (scopeStx : TSyntax ``scopeStx) (x : CommandElabM α)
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
@[inline] def withUnreifyingScope'  (scopeStx : TSyntax ``scopeStx) (x : CommandElabM Unit)
    : CommandElabM (Transition UnreifyScopeResult) := do
  (·.2) <$> withUnreifyingScope scopeStx x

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
