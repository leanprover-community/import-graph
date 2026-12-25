/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Branch
public import ImportGraph.Splice.Scope.Step

import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command

/-!
# Elaborating a command in another scope

`runInScope` goes to another scope by ordinary commands, elaborates something there, and goes back.
It returns these commands, and how the scopes reached differ from those wanted. These are the
stages (see `ImportGraph.Splice.Scope.Divergence` for what can go wrong in each):

* `elabScopeStx` (before this): from a scope specification to a `ScopeCapsule`.
* `captureStackUntil`: from Lean's state to the scopes to be ended, as a `StackCapsule`, and the
  ancestor they were entered from.
* `ScopeCapsule.branchInto`: from the ancestor and the target to the scopes to be entered, as a
  `StackCapsule`. This is pure.
* `StackCapsule.toEnds`: from a `StackCapsule` to the `end`s for it. This is pure too.
* `StackCapsule.toSteps`: from a `StackCapsule` to `Steps`, and to Lean's state after them.
* `Steps.coalesce`: from `Steps` to the commands to be written.

This assumes that the command does not modify the scopes itself. If it does, we may not get back,
and only an `end` which fails is reported (see `FailedEnd`).
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph ImportGraph.Splice

-- `command` does not end the scopes it is for. The innermost scope is still `innermost?`, or the
-- root scope if this is `none`.
structure FailedEnd where
  command : Command
  innermost? : Option ScopeHeader

-- Lean's own message would suggest editing the `end`, which is not in the source.
def FailedEnd.toMessageData (failure : FailedEnd) : MessageData :=
  let innermost := match failure.innermost? with
    | some header => m!"the innermost scope is `{header.toMessageData}`"
    | none => m!"there is no scope left to end"
  m!"[DRAFT] `{failure.command}` is left out, as it is not possible: {innermost}"

/-- How to go from one scope stack to another (ambient) targeted scope stack. Includes the commands
that must be elaborated to get there, and those which failed. (How the scope stack we get to
diverges from the targeted one is in `InScopeResult`.) Note that this is relative to an unspecified current scope and
target scope stack. -/
structure ScopeSwitch where
  /-- `end` commands for leaving the current scope to a point that allows us to construct the rest
  of our new scope stack. E.g., we cannot get to the namespace `Foo.Bar` (by ordinary means) from
  the namespace `Foo.Qux` without `end Qux` first. -/
  ends : Array Command
  -- The `end` commands which would be needed as well, but fail.
  failedEnds : Array FailedEnd
  /-- The steps to the targeted scope (or our best approximation of it). -/
  steps : Steps

/-- The array of commands necessary to effect the switch. -/
def ScopeSwitch.commands (switch : ScopeSwitch) : Array Command :=
  switch.ends ++ switch.steps.commands

/--
The result of figuring out how to move to an ambient targeted scope, run some computation in it
(and the result of running it), then restore the original scope stack (not just the original
scope). Includes the means of switching to the targeted scope and of restoring the original scope
stack.
-/
structure InScopeResult (α : Type) where
  /-- The result of the computation run in the targeted scope (or rather, the approximation of the
  targeted scope we were actually able to construct). -/
  result : Except Exception α
  /-- How to enter the targeted scope. -/
  entering : ScopeSwitch
  -- How the scope we entered differs from the targeted one.
  divergences : Array Divergence
  /-- How to restore the original scope stack. -/
  restoring : ScopeSwitch
  -- How each of the scopes we restored differs from what it was.
  restoredDivergences : Array (StackCapsule.Element × Array Divergence)

-- Ends the scopes of `stack`. Returns the commands which did so, and those which failed.
private def elabEnds (stack : StackCapsule) :
    CommandElabM (Array Command × Array FailedEnd) := do
  let mut ends := #[]
  let mut failed := #[]
  for command in stack.toEnds do
    -- `end` only logs errors.
    let (isKept, _) ← elabObservingMessages command
    if isKept then ends := ends.push command
    else failed := failed.push { command, innermost? := captureScopeHeader? (← getScopes) }
  return (ends, failed)

/-- Figure out how to move to the scope `target`, run `x`, and restore the original scope stack
(not just the original scope). Leaves the state in the final state after performing each of those
actions, and also returns the `ScopeSwitch`es describing how to move into `target` (or rather, our
approximation of it up to `tolerance`; see `ScopeCapsule.isAncestorOf`) and how to restore the
original scope stack afterwards. This assumes that `x` itself does not modify the scopes. -/
def runInScope {α} (target : ScopeCapsule) (x : CommandElabM α)
    (tolerance := Tolerance.default) (modifiersFirst := true) : CommandElabM (InScopeResult α) := do
  -- Roll back the current scope until we find a valid ancestor to the current scope capsule to
  -- some tolerance, capturing the stack capsule `rolledBack` along the way.
  let (rolledBack, ancestor) ← captureStackUntil (·.isAncestorOf target · tolerance)
  -- Construct the stack capsule that gets us from that ancestor to the targeted scope capsule. (How
  -- it diverges from that will show in the scope we reach.)
  let branch := ancestor.branchInto target modifiersFirst
  -- Construct the `end`s for the rolled back stack capsule and execute them
  let (endsBefore, failedEndsBefore) ← elabEnds rolledBack
  -- Convert `branch` into a command sequence and execute them
  let (stepsBefore, _) ← branch.toSteps (mayOpenMore := tolerance.addedOpens)
  -- Collect any divergences, whatever they are due to
  let divergences := (← getScopeCapsule).divergencesFrom target
  -- Run our command.
  let result ← try Except.ok <$> x catch e => pure (.error e)
  -- Construct the `end`s for the `branch` stack capsule and execute them
  let (endsAfter, failedEndsAfter) ← elabEnds branch
  -- Convert the `rolledBack` stack capsule into commands and execute them
  let (stepsAfter, restored) ← rolledBack.toSteps
  return {
    result, divergences
    entering := { ends := endsBefore, failedEnds := failedEndsBefore, steps := stepsBefore }
    restoring := { ends := endsAfter, failedEnds := failedEndsAfter, steps := stepsAfter }
    restoredDivergences := restored.divergencesFrom rolledBack }

end ImportGraph.Splice.Scope
