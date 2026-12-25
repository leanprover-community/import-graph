/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.CommandComponent
public import ImportGraph.Splice.Scope.Divergence

import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command

/-!
# Construct commands that produce a `StackCapsule`
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

/-- A component of a command plus how it changed a scope stack, and any (non-error) messages it logged. Note that this should only be constructed for commands which do not fail. -/
structure Step where
  /-- A component of a command. E.g., instead of `open A B C`, this might just contain `A` for
  `open`.-/
  component : CommandComponent
  /-- The observed change to the scope stack. -/
  effect : Array StackChange
  /-- Messages logged. Note that this does not include error messages, since then the `Step` would not have been constructed. -/
  messages : Array Message := #[]

-- What the step did beyond what was wanted, given how the scope we reached in the end differs from
-- the one targeted.
def Step.extra (step : Step) (divergences : Array Divergence) : List ScopeChange :=
  divergences.toList.filterMap fun
    | .extra change => if step.effect.contains (.inScope change) then some change else none
    | _ => none

-- Why a command does not make the change it is for.
inductive Steps.Failure.Reason where
  -- No command does this.
  | cannotBeWritten
  -- `command` logs an error.
  | rejected (command : Command) (messages : Array Message)
  -- `command` does something else (too).
  | otherEffect (command : Command) (effect : Array ScopeChange)

/-- A change we cannot produce from the current state (given our repertoire of standard surface
commands). -/
structure Steps.Failure where
  change : StackChange
  reason : Steps.Failure.Reason

/-- A sequence of command components changing one (ambient) scope (stack) into another. -/
structure Steps where
  /-- The steps in reverse order, in a `List` instead of `Array` so they can (hypothetically) be
  rearranged. Use `Steps.push` to add a step, since it affects failures. -/
  revSteps : List Step
  /-- Failures that couldn't be resolved. -/
  failures : List Steps.Failure

namespace Steps

def empty : Steps := ⟨[], []⟩

instance : Inhabited Steps := ⟨empty⟩

/-- The steps in the order they should be taken during elaboration. -/
def toList (steps : Steps) : List Step := steps.revSteps.reverse

-- > "if we try something and it fails, we can try rearranging things if we think it might
-- > help/be influenced by previous diffs."
-- So a failure which `step` may influence is forgotten, and the change is tried again.
def push (steps : Steps) (step : Step) : Steps where
  revSteps := step :: steps.revSteps
  failures := steps.failures.filter fun failure =>
    !step.effect.any (·.mayInfluence failure.change)

def fail (steps : Steps) (change : StackChange) (reason : Failure.Reason) : Steps :=
  { steps with failures := { change, reason } :: steps.failures }

def failure? (steps : Steps) (change : StackChange) : Option Failure :=
  steps.failures.find? (·.change == change)

-- The failure which left us with this divergence, if one did.
def failureFor? (steps : Steps) : Divergence → Option Failure
  | .missing change => steps.failure? (.inScope change)
  | _ => none

-- Whether these steps say why there is this divergence: something is missing since we failed to get
-- it, or extra since one of the steps did it.
def explains (steps : Steps) (divergence : Divergence) : Bool :=
  (steps.failureFor? divergence).isSome ||
    steps.revSteps.any fun step => !(step.extra #[divergence]).isEmpty

private def isWorthTrying (steps : Steps) (change : ScopeChange) : Bool :=
  (steps.failure? (.inScope change)).isNone

-- The commands for these steps, coalesced where possible, each with the steps it takes.
def coalesce (steps : Steps) : List (Command × List Step) :=
  steps.toList.splitBy (·.component.canCoalesce ·.component) |>.filterMap fun joined =>
    return (← CommandComponent.join? (joined.map (·.component)), joined)

def commands (steps : Steps) : Array Command := steps.coalesce.toArray.map (·.1)

-- Tries to make `change` on the way from the scope `reached`, which is the current one, to
-- `target`. If this fails, the Lean state is as before.
private def tryChange (steps : Steps) (reached target : ScopeCapsule) (mayOpenMore : Bool)
    (change : ScopeChange) : CommandElabM Steps := do
  let start ← get
  let some component := change.toComponent? start.env reached target mayOpenMore
    | return steps.fail (.inScope change) .cannotBeWritten
  let some command := component.toCommand? | return steps.fail (.inScope change) .cannotBeWritten
  let (isKept, messages) ← elabObservingMessages command
  unless isKept do return steps.fail (.inScope change) (.rejected command messages)
  let after ← getScopeCapsule
  let effect := reached.changesTo after
  let changes := reached.changesTo target
  -- It must get us closer, and not do anything else, but for opening more, which is intended (see
  -- `ScopeChange.toComponent?`).
  let isIntended : ScopeChange → Bool
    | .open _ | .activate _ => true
    | c => changes.contains c
  unless (after.changesTo target).size < changes.size && effect.all isIntended do
    set start
    return steps.fail (.inScope change) (.otherEffect command effect)
  return steps.push { component, effect := effect.map .inScope, messages }

-- > "we have a procedure for, given a diff, stepping closer to the diff by trying some command"
-- Makes the changes from the current scope to `target`, as far as possible. This terminates, since
-- each time, either there is less left to do, or one thing less is worth trying.
--
-- This could be better: a change which failed is tried again after later steps, but not before
-- earlier ones, though one of them might be in its way. That would take going back to an earlier
-- state and redoing the steps since, which is not worth it until we know of a case that needs it.
private partial def approach (steps : Steps) (target : ScopeCapsule) (mayOpenMore : Bool) :
    CommandElabM Steps := do
  let reached ← getScopeCapsule
  let some change := (reached.changesTo target).find? fun change =>
    reached.isReadyFor change && steps.isWorthTrying change | return steps
  approach (← steps.tryChange reached target mayOpenMore change) target mayOpenMore

end Steps

-- Enters the scope of `header`. If this fails, the Lean state is as before.
private def Steps.enter (steps : Steps) (header : ScopeHeader) : CommandElabM Steps := do
  let outer ← getScopeCapsule
  let component := CommandComponent.enter header
  let some command := component.toCommand? | return steps.fail (.enter header) .cannotBeWritten
  let (isKept, messages) ← elabObservingMessages command
  unless isKept do return steps.fail (.enter header) (.rejected command messages)
  let changes := outer.changesTo (← getScopeCapsule)
  return steps.push { component, messages, effect := #[.enter header] ++ changes.map .inScope }

-- Enters the scopes of `stack` from the current scope, leaving Lean's state there. Returns the
-- steps this took, and `stack` as it turned out: with the scope we reached for each of its elements
-- (even if it could not be entered). If `mayOpenMore`, more namespaces may be opened, where that
-- reads better (see `Tolerance.addedOpens`).
def StackCapsule.toSteps (stack : StackCapsule) (mayOpenMore := false) :
    CommandElabM (Steps × StackCapsule) := do
  let mut steps := Steps.empty
  let mut reached := #[]
  for { header, scope } in stack.elements do
    steps ← (← steps.enter header).approach scope mayOpenMore
    reached := reached.push { header, scope := ← getScopeCapsule }
  return (steps, { elements := reached.toList })

/-! ## Messages -/

-- What `command` does beyond what it is for.
def alsoToMessageData (command : Command) (extra : List ScopeChange) : MessageData :=
  let opened := extra.filterMap fun | .open d => some d | _ => none
  let activated := extra.filterMap fun | .activate ns => some ns | _ => none
  if opened.length == extra.length then m!"`{command}` also opens: {opened}"
  else if activated.length == extra.length then m!"`{command}` also activates: {activated}"
  else m!"`{command}` also does{indentD (m!"\n".joinSep (extra.map toMessageData))}"

end ImportGraph.Splice
