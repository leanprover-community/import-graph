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

/-- A change we cannot produce from the current state (given our repertoire of standard surface
commands). -/
structure Steps.Failure where
  change : ScopeChange
  reason : Divergence.Reason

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

def fail (steps : Steps) (change : ScopeChange) (reason : Divergence.Reason) : Steps :=
  { steps with failures := { change, reason } :: steps.failures }

def failure? (steps : Steps) (change : ScopeChange) : Option Failure :=
  steps.failures.find? (·.change == change)

private def isWorthTrying (steps : Steps) (change : ScopeChange) : Bool :=
  (steps.failure? change).isNone

-- The commands for these steps, coalesced where possible.
def commands (steps : Steps) : Array Command :=
  CommandComponent.render (steps.toList.map (·.component))

-- Tries to make `change` on the way from the scope `reached`, which is the current one, to
-- `target`. If this fails, the Lean state is as before.
private def tryChange (steps : Steps) (reached target : ScopeCapsule) (mayOpenMore : Bool)
    (change : ScopeChange) : CommandElabM Steps := do
  if let .changeVariable v _ := change then
    unless reached.vars.any (·.isLike v) do return steps.fail change .notDeclared
  let start ← get
  let some component := change.toComponent? start.env reached target mayOpenMore
    | return steps.fail change .cannotBeWritten
  let some command := component.toCommand? | return steps.fail change .cannotBeWritten
  let (isKept, messages) ← elabObservingMessages command
  unless isKept do return steps.fail change (.rejected command messages)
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
    return steps.fail change (.otherEffect command effect)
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
  let some change := (reached.changesTo target).find? steps.isWorthTrying | return steps
  approach (← steps.tryChange reached target mayOpenMore change) target mayOpenMore

end Steps

-- Enters the scopes of `stack` from the current scope, leaving Lean's state there. Returns the
-- steps this took, and how the scopes reached differ from those of `stack`. If `mayOpenMore`, more
-- namespaces may be opened, where that reads better (see `Tolerance.addedOpens`).
def StackCapsule.toSteps (stack : StackCapsule) (mayOpenMore := false) :
    CommandElabM (Steps × Array LocatedDivergence) := do
  let mut steps := Steps.empty
  let mut divergences : Array LocatedDivergence := #[]
  for element@{ header, scope := target } in stack.elements do
    let outer ← getScopeCapsule
    let component := .enter header
    let (kept?, messages) ← elabObservingMessages? component.toCommand?
    if kept?.isSome then
      let effect := #[.enter header] ++ (outer.changesTo (← getScopeCapsule)).map .inScope
      steps := steps.push { component, effect, messages }
    else
      divergences := divergences.push
        { divergence := .notEntered header messages, location := .entering element }
    steps ← steps.approach target mayOpenMore
    let new := (← getScopeCapsule).divergencesFrom target (start := outer)
      (reason? := fun change => (steps.failure? change).map (·.reason))
      (command? := fun change => do
        (← steps.revSteps.find? (·.effect.contains (.inScope change))).component.toCommand?)
    for divergence in new do
      unless divergences.any (·.divergence.covers divergence) do
        divergences := divergences.push { divergence, location := .entering element }
  return (steps, divergences)

end ImportGraph.Splice
