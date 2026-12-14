/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Unreify.Section
public import ImportGraph.Splice.Scope.Capsule.Unreify.Open
public import ImportGraph.Splice.Scope.Capsule.Unreify.Options
public import ImportGraph.Splice.Scope.Capsule.Unreify.Var
public import ImportGraph.Splice.Scope.Capsule.Basic.Core
public import ImportGraph.Splice.Scope.Capsule.Parser
public import ImportGraph.Util.Diff.Basic

import ImportGraph.Splice.Scope.Capsule.Capture.Core
import ImportGraph.Splice.Scope.Capsule.SectionStack
import ImportGraph.Splice.Scope.Modify
import ImportGraph.Splice.Scope.Capsule.Syntax.Core

/-! # Unreifying scope capsules -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice.Scope

structure UnreifyUniversesResult where
  universeCmd? : Option (TSyntax ``Parser.Command.universe)
  unwantedPreexistingUniverses : List Name
  /-- If the universes have a new relative order, `some newOrder`. -/
  newOrder? : Option (List Name)
  msgs : Array Message := #[]

def unreifyUniverses (tgtLevelNames : List Name)
    : CommandElabM UnreifyUniversesResult := do
  let currentUniverses := (← getScope).levelNames
  -- TODO: fix + report
  let newUniverses := tgtLevelNames.filter (!currentUniverses.contains ·)
  let (universeCmd?, msgs) ← elabObservingMessages? <|←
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
  msgs : Array Message := #[]

def unreifyNamespace (ns : Name)
    : CommandElabM UnreifyNamespaceResult := do
  -- Hypothetically we could also end until scopes, universes, vars are correct.
  -- Also hypothetically we could modify the declarations...
  let (plannedEndCmds, namespaceCmd?) ← endAndEnterNsCmds ns (← getScopes)
  let mut endCmds := #[]
  let mut msgs := #[]
  for cmd in plannedEndCmds do
    let (kept, cmdMsgs) ← elabObservingMessages cmd
    if kept then endCmds := endCmds.push cmd
    msgs := msgs ++ cmdMsgs
  let (namespaceCmd?, namespaceMsgs) ← elabObservingMessages? namespaceCmd?
  return { endCmds, namespaceCmd?, msgs := msgs ++ namespaceMsgs }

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
  let atClause (clause? : Option Syntax) (stepMsgs : Array Message) :=
    stepMsgs.map fun msg => (clause?.getD stx, msg.severity, msg.data)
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
      msgs := msgs ++ elabMsgs.map fun msg => (ref, msg.severity, msg.data)
    | .unexpectedOpens stx new =>
      msgs := msgs.push (ref, .warning, m!"`{stx}` also opens: {new}")
    | .alreadyOpen => pure ()
  for (scope, res) in r.openScopedsResult.results do
    let ref := scopeRef scope
    match res with
    | .unknownNamespace ns =>
      msgs := msgs.push (ref, .error, m!"Unknown namespace `{ns}`")
    | .elabFailed _ elabMsgs | .activated _ _ elabMsgs =>
      msgs := msgs ++ elabMsgs.map fun msg => (ref, msg.severity, msg.data)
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
      msgs := msgs ++ optMsgs.map fun msg => (ref, msg.severity, msg.data)
    | .alreadySet => pure ()
  for (v, res) in r.variableResult.results do
    -- The variable's own identifier if it has a position, else its binder, else the clause.
    let ref := [v.id?.map (·.2.raw), some v.srcDecl.raw].reduceOption.find? (·.getPos?.isSome)
      |>.getD ((vars.map (·.raw)).getD stx)
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref, .error, m!"Cannot be written as `variable` syntax")
    | .elabFailed _ varMsgs | .added _ varMsgs =>
      msgs := msgs ++ varMsgs.map fun msg => (ref, msg.severity, msg.data)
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

end ImportGraph.Splice.Scope
