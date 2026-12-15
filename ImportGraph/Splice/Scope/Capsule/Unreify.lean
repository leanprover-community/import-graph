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
public import ImportGraph.Splice.Scope.Capsule.SectionStack

import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command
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
  -- The scopes ended by `endCmds`, outermost first.
  endedIncrements : Array ScopeIncrement := #[]
  namespaceCmd? : Option Command := none -- TODO: we know it's a `namespace` command
  msgs : Array Message := #[]

def unreifyNamespace (tgtNamespace : Name)
    : CommandElabM UnreifiedNamespace := do
  -- Hypothetically we could also end until scopes, universes, vars are correct.
  -- Also hypothetically we could modify the declarations...
  let scopes ← getScopes
  let activeScopesStack := (← getEnv).activeScopesStack
  let (plannedEndCmds, namespaceCmd?) ← endAndEnterNsCmds tgtNamespace scopes
  let mut endCmds := #[]
  let mut msgs := #[]
  for cmd in plannedEndCmds do
    let (kept, cmdMsgs) ← elabObservingMessages cmd
    if kept then endCmds := endCmds.push cmd
    msgs := msgs ++ cmdMsgs
  -- Recorded after ending, so that only the scopes which were actually ended are included.
  let endedIncrements :=
    captureIncrements (scopes.length - (← getScopes).length) scopes activeScopesStack
  let (namespaceCmd?, namespaceMsgs) ← elabObservingMessages? namespaceCmd?
  return { endCmds, endedIncrements, namespaceCmd?, msgs := msgs ++ namespaceMsgs }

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

/-- The surface syntax commands produced by unreification. -/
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
    Array (Syntax × MessageSeverity × MessageData) := Id.run do
  let malformed := #[(stx.raw, .error, m!"Malformed scope specification")]
  let `(scopeStx| $[$sectionHeader section]? $[universe $us*]? $[namespace $ns]? $[$opens]?
      $[$openScoped]? $[$setOptions]? $[$vars]?) := stx | return malformed
  let some tgt := ScopeCapsule.ofSyntax? stx | return malformed
  -- Each message is placed on the syntax it concerns if we find it, or else on `stx` (see the end).
  -- Messages from parts which we do not (yet) associate with particular syntax are placed on that
  -- part's syntax in `stx` (e.g. its `namespace ...`).
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for msg in r.unreifiedNamespace.msgs do
    msgs := msgs.push (ns, msg.severity, msg.data)
  for msg in r.unreifiedSection.msgs do
    msgs := msgs.push (sectionHeader, msg.severity, msg.data)
  for msg in r.unreifiedUniverses.msgs do
    msgs := msgs.push (us.map (mkNullNode ·), msg.severity, msg.data)
  msgs := msgs ++ r.unreifiedOpenDecls.messages opens
  msgs := msgs ++ r.unreifiedActiveScopes.messages tgt.currNamespace tgt.openDecls
    r.unreifiedOpenDecls ns opens openScoped
  msgs := msgs ++ r.unreifiedOptions.messages setOptions
  msgs := msgs ++ r.unreifiedVars.messages vars
  return msgs.map fun (ref?, severity, data) => (ref?.getD stx, severity, data)

structure UnreifiedIncrement where
  -- `none` if entering the increment failed.
  entryCmd? : Option Command := none
  -- The increment's scope: the scope it was entered from, extended by the increment's difference.
  tgt : ScopeCapsule
  unreifiedScope : UnreifiedScope
  -- Messages from entering the increment.
  msgs : Array Message := #[]

-- Enters the increment from the current scope, then unreifies the increment's scope there, which
-- adds what the increment added to the scope it was entered from.
def ScopeIncrement.reenter (incr : ScopeIncrement) : CommandElabM UnreifiedIncrement := do
  let tgt := (← getScopeCapsule).extend incr.diff
  let entryCmd : Command ← match incr.kind with
    | .namespace => `(command| namespace $(← mkIdentFromRef incr.diff.currNamespace))
    | .section name? => do
      let name? ← name?.mapM (mkIdentFromRef ·)
      match ← incr.diff.toSection.toSyntax? with
      | some header => `(command| $header:sectionHeader section $[$name?]?)
      | none => `(command| section $[$name?]?)
  let (kept, msgs) ← elabObservingMessages entryCmd
  let unreifiedScope ← tgt.unreify
  return { entryCmd? := if kept then some entryCmd else none, tgt, unreifiedScope, msgs }

structure UnreifiedRoundTrip where
  entering : UnreifiedScope
  -- Entered after `entering`'s namespace commands when they do not enter a new namespace, so that
  -- what `entering` adds to a scope it did not end is removed when restoring.
  sectionCmd? : Option (TSyntax ``Parser.Command.section) := none
  -- Restoring: `end` back to the scope `entering` did not end, then reenter the increments it
  -- ended.
  endCmds : Array (TSyntax ``Parser.Command.end) := #[]
  endMsgs : Array Message := #[]
  reentered : Array UnreifiedIncrement := #[]

def UnreifiedRoundTrip.enteringCommands (r : UnreifiedRoundTrip) : Array Command := Id.run do
  let ns := r.entering.unreifiedNamespace
  let mut cmds : Array Command := ns.endCmds
  if let some cmd := ns.namespaceCmd? then cmds := cmds.push cmd
  if let some cmd := r.sectionCmd? then cmds := cmds.push cmd
  return cmds ++ { r.entering with unreifiedNamespace := {} }.commands

def UnreifiedRoundTrip.restoringCommands (r : UnreifiedRoundTrip) : Array Command := Id.run do
  let mut cmds : Array Command := r.endCmds
  for incr in r.reentered do
    if let some cmd := incr.entryCmd? then cmds := cmds.push cmd
    cmds := cmds ++ incr.unreifiedScope.commands
  return cmds

-- The messages from restoring. None of them have syntax to point to, so their refs have no
-- position.
def UnreifiedRoundTrip.restoringMessages (r : UnreifiedRoundTrip) :
    CommandElabM (Array (Syntax × MessageSeverity × MessageData)) := do
  let mut msgs := #[]
  for msg in r.endMsgs do msgs := msgs.push (.missing, msg.severity, msg.data)
  for incr in r.reentered do
    for msg in incr.msgs do msgs := msgs.push (.missing, msg.severity, msg.data)
    msgs := msgs ++ incr.unreifiedScope.messages (← incr.tgt.toSyntax)
  return msgs

/-- Unreifies the scope, evaluates `x`, then restores the starting scope stack. Returns `(a, r)`,
where `a` is the value produced by `x` and `r` records unreifying `tgt` and restoring. -/
def withUnreifyingScope (tgt : ScopeCapsule) (x : CommandElabM α) :
    CommandElabM (α × UnreifiedRoundTrip) := do
  let depth := (← getScopes).length
  let unreifiedNamespace ← unreifyNamespace tgt.currNamespace
  let baseDepth := depth - unreifiedNamespace.endedIncrements.foldl (· + ·.numScopes) 0
  let sectionCmd? ← if unreifiedNamespace.namespaceCmd?.isSome then pure none else do
    if (← tgt.toSyntax).raw.structEq (← (← getScopeCapsule).toSyntax) then pure none else
      let cmd ← `(Parser.Command.section| section)
      elabCommand cmd
      pure (some cmd)
  let entering := { (← tgt.unreify) with unreifiedNamespace }
  let a ← x
  let scopes ← getScopes
  let mut endCmds := #[]
  let mut endMsgs := #[]
  for cmd in ← (revSectionStackTake (scopes.length - baseDepth) scopes).toEndCommands do
    let (kept, msgs) ← elabObservingMessages cmd
    if kept then endCmds := endCmds.push cmd
    endMsgs := endMsgs ++ msgs
  let mut reentered := #[]
  for incr in unreifiedNamespace.endedIncrements do
    reentered := reentered.push (← incr.reenter)
  return (a, { entering, sectionCmd?, endCmds, endMsgs, reentered })

/-- Unreifies the scope, evaluates `x`, then restores the starting scope stack. See
`withUnreifyingScope`. -/
@[inline] def withUnreifyingScope' (tgt : ScopeCapsule) (x : CommandElabM Unit) :
    CommandElabM UnreifiedRoundTrip := do
  (·.2) <$> withUnreifyingScope tgt x

end Scope

end ImportGraph.Splice
