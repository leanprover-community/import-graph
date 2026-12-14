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
public import ImportGraph.Splice.Scope.Capsule.Basic
public import ImportGraph.Splice.Scope.Capsule.Parser
public import ImportGraph.Util.Diff.Basic

import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command
import ImportGraph.Splice.Scope.Capsule.SectionStack
import ImportGraph.Splice.Scope.Modify
import ImportGraph.Splice.Scope.Capsule.Syntax

/-! # Unreifying scope capsules -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

namespace Scope

structure UnreifiedUniverses where
  universeCmd? : Option (TSyntax ``Parser.Command.universe)
  unwantedPreexistingUniverses : List Name
  /-- If the universes have a new relative order, `some newOrder`. -/
  newOrder? : Option (List Name)
  msgs : Array Message := #[]

def unreifyUniverses (tgtUniverses : List Name)
    : CommandElabM UnreifiedUniverses := do
  let currentUniverses := (← getScope).levelNames
  -- TODO: fix + report
  let newUniverses := tgtUniverses.filter (!currentUniverses.contains ·)
  let (universeCmd?, msgs) ← elabObservingMessages? <|←
    if newUniverses.isEmpty then pure none else
      let ids ← newUniverses.toArray.reverse.mapM mkIdentFromRef
      `(Parser.Command.universe| universe $ids*)
  -- TODO: `none` when there are no new universes; compute the unwanted preexisting universes and
  -- the new relative order.
  let newOrder? := if tgtUniverses.isEmpty then none else
    let newOrder := (newUniverses ++ currentUniverses).filter tgtUniverses.contains
    if newOrder == tgtUniverses then none else some newOrder
  return {
    universeCmd?, newOrder?, msgs
    unwantedPreexistingUniverses := currentUniverses.filter (!tgtUniverses.contains ·) }

structure UnreifiedNamespace where
  endCmds : Array (TSyntax ``Parser.Command.end) := #[]
  namespaceCmd? : Option Command := none -- TODO: we know it's a `namespace` command
  msgs : Array Message := #[]

def unreifyNamespace (tgtNamespace : Name)
    : CommandElabM UnreifiedNamespace := do
  -- Hypothetically we could also end until scopes, universes, vars are correct.
  -- Also hypothetically we could modify the declarations...
  let (plannedEndCmds, namespaceCmd?) ← endAndEnterNsCmds tgtNamespace (← getScopes)
  let mut endCmds := #[]
  let mut msgs := #[]
  for cmd in plannedEndCmds do
    let (kept, cmdMsgs) ← elabObservingMessages cmd
    if kept then endCmds := endCmds.push cmd
    msgs := msgs ++ cmdMsgs
  let (namespaceCmd?, namespaceMsgs) ← elabObservingMessages? namespaceCmd?
  return { endCmds, namespaceCmd?, msgs := msgs ++ namespaceMsgs }

structure UnreifiedScope where
  unreifiedNamespace : UnreifiedNamespace
  unreifiedSection : UnreifiedSection
  unreifiedUniverses : UnreifiedUniverses
  unreifiedOpenDecls : UnreifiedOpenDecls
  unreifiedActiveScopes : UnreifiedActiveScopes
  unreifiedOptions : UnreifiedOptions
  unreifiedVars : UnreifiedVars

end Scope

open Scope in
def ScopeCapsule.unreify (tgt : ScopeCapsule) : CommandElabM UnreifiedScope := do
  -- Must be first: pops scopes
  let unreifiedNamespace ← unreifyNamespace tgt.currNamespace
  let unreifiedSection ← tgt.toSection.unreify
  let unreifiedUniverses ← unreifyUniverses tgt.levelNames
  let unreifiedOpenDecls ← unreifyOpenDecls tgt.openDecls
  let unreifiedActiveScopes ← unreifyActiveScopes tgt.activeScopes
  -- TODO: log result info
  -- Technically this might influence variable elaboration. Ideally we'd figure out which were
  -- active for which variables.
  let unreifiedOptions ← tgt.userOpts.unreify
  let unreifiedVars ← unreifyVars tgt.vars
  return {
    unreifiedNamespace, unreifiedSection, unreifiedUniverses, unreifiedOpenDecls
    unreifiedActiveScopes, unreifiedOptions, unreifiedVars }

namespace Scope

/-- The commands produce -/
def UnreifiedScope.commands (r : UnreifiedScope) : Array Command := Id.run do
  let mut cmds : Array Command := r.unreifiedNamespace.endCmds
  if let some cmd := r.unreifiedNamespace.namespaceCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.unreifiedSection.sectionCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.unreifiedUniverses.universeCmd? then
    cmds := cmds.push cmd
  cmds := cmds ++ r.unreifiedOpenDecls.openCmds
  if let some cmd := r.unreifiedActiveScopes.openScopedCmd? then
    cmds := cmds.push cmd
  cmds := cmds ++ r.unreifiedOptions.setOptionCmds
  if let some cmd := r.unreifiedVars.variableCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.unreifiedVars.includeCmd? then
    cmds := cmds.push cmd
  if let some cmd := r.unreifiedVars.omitCmd? then
    cmds := cmds.push cmd
  return cmds

-- TODO: unwanted preexisting parts are not in `stx`, so have no ref there.
def UnreifiedScope.messages (r : UnreifiedScope) (stx : TSyntax ``scopeStx) :
    CommandElabM (Array (Syntax × MessageSeverity × MessageData)) := do
  let `(scopeStx| $[$sectionHeader section]? $[universe $us*]? $[namespace $ns]? $[$opens]?
      $[$openScoped]? $[$setOptions]? $[$vars]?) := stx | throwUnsupportedSyntax
  let some tgt := ScopeCapsule.ofSyntax? stx | throwUnsupportedSyntax
  -- Each message is placed on the syntax it concerns if we find it, or else on `stx` (see the end).
  -- Messages from steps which we do not (yet) associate with particular syntax are placed on that
  -- step's part of `stx` (e.g. its `namespace ...`).
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for msg in r.unreifiedNamespace.msgs do
    msgs := msgs.push (ns, msg.severity, msg.data)
  for msg in r.unreifiedSection.msgs do
    msgs := msgs.push (sectionHeader, msg.severity, msg.data)
  for msg in r.unreifiedUniverses.msgs do
    msgs := msgs.push (us.map (mkNullNode ·), msg.severity, msg.data)
  for (o, res) in r.unreifiedOpenDecls.results do
    let ref? : Option Syntax := do o.findSyntax? (← opens)
    match res with
    | .unknownNamespace ns =>
      msgs := msgs.push (ref?, .error, m!"Unknown namespace `{ns}`")
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Cannot be written as `open` syntax")
    | .elabFailed _ elabMsgs | .opened _ _ elabMsgs =>
      for msg in elabMsgs do
        msgs := msgs.push (ref?, msg.severity, msg.data)
    | .unexpectedOpens stx new =>
      msgs := msgs.push (ref?, .warning, m!"`{stx}` also opens: {new}")
    | .alreadyOpen => pure ()
  -- Whether unreifying `o` failed (and so has been reported already).
  let openFailed (o : OpenDecl) :=
    match r.unreifiedOpenDecls.results.find? (·.1 == o) with
    | some (_, .opened ..) | some (_, .alreadyOpen) | none => false
    | some _ => true
  for (scope, res) in r.unreifiedActiveScopes.results do
    -- An implied scope is reported where the target implies it. If an open declaration implying it
    -- failed, then failing to activate the scope is a consequence of that, so is not reported.
    let (ref?, isConsequence) : Option Syntax × Bool :=
      match activeScopeOrigin tgt.currNamespace tgt.openDecls scope with
      | .extra => (do Lean.OpenDecl.findScopeSyntax? scope (← openScoped), false)
      | .impliedByOpen o => (do o.findSyntax? (← opens), openFailed o)
      | .impliedByNamespace => (ns, false)
    match res with
    | .unknownNamespace n =>
      unless isConsequence do msgs := msgs.push (ref?, .error, m!"Unknown namespace `{n}`")
    | .elabFailed _ elabMsgs =>
      unless isConsequence do
        for msg in elabMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
    | .activated _ _ elabMsgs =>
      for msg in elabMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
    | .unexpectedScopes id new =>
      unless isConsequence do
        msgs := msgs.push (ref?, .warning, m!"`open scoped {id}` also activates: {new.toList}")
    | .alreadyActive => pure ()
  for ((key, val), res) in r.unreifiedOptions.results do
    let ref? : Option Syntax := do Lean.Options.findKeySyntax? key (← setOptions)
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Value `{val}` cannot be written as `set_option` syntax")
    | .elabFailed _ optMsgs | .set _ optMsgs =>
      for msg in optMsgs do
        msgs := msgs.push (ref?, msg.severity, msg.data)
    | .alreadySet => pure ()
  for (v, res) in r.unreifiedVars.results do
    -- The variable's own identifier, else its binder.
    let ref? : Option Syntax := match v.id? with
      | some (_, id) => id
      | none => v.srcDecl
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Cannot be written as `variable` syntax")
    | .elabFailed _ varMsgs | .added _ varMsgs =>
      for msg in varMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
  for msg in r.unreifiedVars.msgs do
    msgs := msgs.push (vars, msg.severity, msg.data)
  return msgs.map fun (ref?, severity, data) => (ref?.getD stx, severity, data)

open Diff in
/-- Unreifies the scope, evaluates `x`, then restores the saved starting scope. Returns
`(a, { initial, final : UnreifiedScope })`, where `a` is the value produced by `x`, `initial`
is the result of unreifying `tgt` and `final` is the result of restoring the initial scope. -/
def withUnreifyingScope (tgt : ScopeCapsule) (x : CommandElabM α)
    : CommandElabM (α × Transition UnreifiedScope) := do
  let startingScope ← getScopeCapsule
  -- Initial unreification pre-`x`
  let initial ← tgt.unreify
  let a ← x
  -- restore starting scope
  let final ← startingScope.unreify
  return (a, { initial, final })

open Diff in
/-- Unreifies the scope, evaluates `x`, then restores the saved starting scope. Returns
`{ initial, final : UnreifiedScope }`, where `initial` is the result of unreifying `tgt`
and `final` is the result of restoring the initial scope. -/
@[inline] def withUnreifyingScope'  (tgt : ScopeCapsule) (x : CommandElabM Unit)
    : CommandElabM (Transition UnreifiedScope) := do
  (·.2) <$> withUnreifyingScope tgt x

end Scope

end ImportGraph.Splice
