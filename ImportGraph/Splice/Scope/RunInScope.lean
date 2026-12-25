/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Branch
public import ImportGraph.Splice.Scope.Step

import ImportGraph.Splice.Scope.Capsule.Command

/-!
# Elaborating a command in another scope

`runInScope` goes to another scope by ordinary commands, elaborates something there, and goes back.
It returns these commands, and how the scopes reached differ from those wanted. These are the
stages:

* `elabScopeStx` (before this): from a scope specification to a `ScopeCapsule`.
* `captureStackUntil`: from Lean's state to the scopes to be ended, as a `StackCapsule`, and the
  ancestor they were entered from.
* `ScopeCapsule.branchInto`: from the ancestor and the target to the scopes to be entered, as a
  `StackCapsule`. This is pure.
* `StackCapsule.toEnds`: from a `StackCapsule` to the `end`s for it. This is pure too.
* `StackCapsule.toSteps`: from a `StackCapsule` to `Steps`, and to Lean's state after them.
* `Steps.commands`: from `Steps` to the commands to be written.

TODO: what the command does to the scopes is not undone (see `Divergence.commandChangesScopes`). To
do so, one would capture the stack again after the command, and work out how to get from there to
the one at first, instead of ending the scopes entered.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph.Splice

/-- How to go from one scope stack to another (ambient) targeted scope stack. Includes the commands
that must be elaborated to get there, and information on how the targeted scope stack diverges from
the one `steps` brings us into. Note that this is relative to an unspecified current scope and
target scope stack. -/
structure ScopeSwitch where
  /-- `end` commands for leaving the current scope to a point that allows us to construct the rest
  of our new scope stack. E.g., we cannot get to the namespace `Foo.Bar` (by ordinary means) from
  the namespace `Foo.Qux` without `end Qux` first. -/
  ends : Array Command
  /-- The steps to the targeted scope (or our best approximation of it; see
  `ScopeSwitch.divergences`.) -/
  steps : Steps
  /-- How the scope we end up in diverges from the (ambient) targeted one. -/
  divergences : Array Divergence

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
  /-- How to restore the original scope stack. -/
  restoring : ScopeSwitch

/-- Figure out how to move to the scope `target`, run `x`, and restore the original scope stack
(not just the original scope). Leaves the state in the final state after performing each of those
actions, and also returns the `ScopeSwitch`es describing how to move into `target` (or rather, our
approximation of it up to `tolerance`; see `ScopeCapsule.isAncestorOf`) and how to restore the
original scope stack afterwards. This assumes that `x` itself does not modify the scopes. -/
def runInScope {α} (target : ScopeCapsule) (x : CommandElabM α)
    (tolerance := Tolerance.default) (modifiersFirst := true) : CommandElabM (InScopeResult α) := do
  let start ← captureStack
  -- Roll back the current scope until we find a valid ancestor to the current scope capsule to
  -- some tolerance, capturing the stack capsule `rolledBack` along the way.
  let (rolledBack, ancestor) ← captureStackUntil (·.isAncestorOf target · tolerance)
  -- Construct the stack capsule that gets us from that ancestor to the targeted
  -- scope capsule; collect any divergences
  let (branch, branchDivergences) := ancestor.branchInto target modifiersFirst
  -- Construct the `end`s for the rolled back stack capsule and execute them
  let endsBefore := rolledBack.toEnds
  endsBefore.forM (elabCommand ·)
  -- Convert `branch` into a command sequence and execute them
  let (stepsBefore, divergencesBefore) ← branch.toSteps (mayOpenMore := tolerance.extraOpens)
  let entering := {
    ends := endsBefore, steps := stepsBefore
    divergences := branchDivergences ++ divergencesBefore }
  -- Capture the stack and run our command.
  let stackBefore ← captureStack
  let result ← try Except.ok <$> x catch e => pure (.error e)
  let changesScopes := (← captureStack) != stackBefore
  -- Construct the `end`s for the `branch` stack capsule and execute them
  let endsAfter := branch.toEnds
  endsAfter.forM (elabCommand ·)
  -- Convert the `rolledBack` stack capsule into commands
  let (stepsAfter, divergencesAfter) ← rolledBack.toSteps
  -- See if we successfully returned to the original scope stack
  let isUndone := !changesScopes || (← captureStack) == start
  let restoring := {
    ends := endsAfter, steps := stepsAfter
    divergences := (if isUndone then #[] else #[.commandChangesScopes]) ++ divergencesAfter }
  return { result, entering, restoring }

/-! ## Messages -/

-- The part of the scope specification `spec` which asks for `change`, if any.
private def locateChange? (spec : TSyntax ``scopeStx) (change : ScopeChange) :
    Option Syntax :=
  match spec with
  | `(scopeStx| $[$_ section]? $[universe $universes?*]? $[namespace $_]? $[$opens?]?
      $[$openScoped?]? $[$setOptions?]? $[$_]?) =>
    match change with
    -- If a universe is given twice, it is the second which cannot be declared.
    | .declareUniverse u => do (← universes?).findRev? (·.getId == u)
    | .open d => do Lean.OpenDecl.findSyntax? d (← opens?)
    | .activate ns => do Lean.OpenDecl.findScopeSyntax? ns (← openScoped?)
    | .setOption k _ => do Lean.Options.findKeySyntax? k (← setOptions?)
    -- Variables come with the syntax they were specified by.
    | .declareVariable v | .changeVariable v _ => v.ref
  | _ => none

-- What to log about a switch: the divergences, but for those which `tolerance` allows (unless
-- they are only informative), and what the commands logged. If the scope to go to is that of
-- `spec?` (and not the stack there was at first), each message comes with the part of `spec?` it
-- concerns, or else all of it.
def ScopeSwitch.messages (switch : ScopeSwitch) (tolerance : Tolerance)
    (spec? : Option (TSyntax ``scopeStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let whole? := spec?.map (·.raw)
  let locate? (change : ScopeChange) := (do locateChange? (← spec?) change) <|> whole?
  let mut messages := #[]
  for step in switch.steps.toList do
    let ref? := (step.effect.findSome? fun
      | .inScope change => some (locate? change)
      | .enter .. => none).getD whole?
    for msg in step.messages do messages := messages.push (ref?, msg.severity, msg.data)
  for d in switch.divergences do
    let ref? := match d with
      | .missing change _ => locate? change
      | _ => whole?
    for (severity, data) in d.toMessages do
      if tolerance.allows d && severity != .information then continue
      messages := messages.push (ref?, severity, data)
  return messages

end ImportGraph.Splice.Scope
