/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Component
public import ImportGraph.Splice.Scope.Divergence

import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command

/-!
# From a stack capsule to commands

> "Turning a stack capsule (in a given Lean scope) into a sequence of commands + Lean state + more
> divergences that produce it."

`StackCapsule.toSteps` enters each of the scopes in turn, and works towards what it should be: it
compares the scope reached with it (`ScopeCapsule.changesTo`), makes the first change by
elaborating a command, sees what that did, and compares again. So nothing here is a prediction. The
Lean state it leaves is where these commands lead.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

-- > "I'm imagining that each command comes with the change produced for it."
structure Step where
  component : CommandComponent
  -- What it did, as observed.
  effect : Array StackChange
  -- What it logged; no errors, or it would have been undone.
  messages : Array Message := #[]

-- A change which cannot be made from the current state, as far as we know.
structure Steps.Failure where
  change : ScopeChange
  reason : Divergence.Reason

-- > "this rearranging suggests something more like a List rather than an Array; it might be in
-- > 'reverse order' behind the scenes, which is alright, as long as we name it appropriately and
-- > maybe wrap it in a structure to control the API."
structure Steps where
  -- The newest first.
  private revSteps : List Step
  private failures : List Steps.Failure

namespace Steps

def empty : Steps := ⟨[], []⟩

instance : Inhabited Steps := ⟨empty⟩

-- In the order in which they were taken.
def toList (steps : Steps) : List Step := steps.revSteps.reverse

-- > "if we try something and it fails, we can try rearranging things if we think it might
-- > help/be influenced by previous diffs."
-- So a failure which `step` may influence is forgotten, and the change is tried again.
private def push (steps : Steps) (step : Step) : Steps where
  revSteps := step :: steps.revSteps
  failures := steps.failures.filter fun failure =>
    !step.effect.any (·.mayInfluence failure.change)

private def fail (steps : Steps) (change : ScopeChange) (reason : Divergence.Reason) : Steps :=
  { steps with failures := { change, reason } :: steps.failures }

private def failure? (steps : Steps) (change : ScopeChange) : Option Failure :=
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
  let commands := CommandComponent.render [component]
  if commands.isEmpty then return steps.fail change .cannotBeWritten
  let (isKept, messages) ← observingMessages (commands.forM (elabCommand ·))
  unless isKept do return steps.fail change (.rejected messages)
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
    return steps.fail change (.otherEffect effect)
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
-- namespaces may be opened, where that reads better.
def StackCapsule.toSteps (stack : StackCapsule) (mayOpenMore := false) :
    CommandElabM (Steps × Array Divergence) := do
  let mut steps := Steps.empty
  let mut divergences : Array Divergence := #[]
  for { header, scope := target } in stack.elements do
    let outer ← getScopeCapsule
    let modifiers := match header with
      | .namespace _ => {}
      | .section _ => target.toSection \ outer.toSection
    let component := .enter header modifiers
    let (isKept, messages) ←
      observingMessages ((CommandComponent.render [component]).forM (elabCommand ·))
    if isKept then
      let effect := #[.enter header modifiers]
        ++ (outer.changesTo (← getScopeCapsule)).map .inScope
      steps := steps.push { component, effect, messages }
    else divergences := divergences.push (.notEntered header messages)
    steps ← steps.approach target mayOpenMore
    let new := (← getScopeCapsule).divergencesFrom target
      fun change => (steps.failure? change).map (·.reason)
    -- What differs in a scope also does in those entered from it.
    divergences := divergences ++ new.filter fun d => !divergences.any d.isLike
  return (steps, divergences)

end ImportGraph.Splice
