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

-- Going from one scope to another: ending some scopes, and then entering others.
structure ScopeSwitch where
  ends : Array Command
  steps : Steps
  divergences : Array Divergence

def ScopeSwitch.commands (switch : ScopeSwitch) : Array Command :=
  switch.ends ++ switch.steps.commands

structure InScopeResult (α : Type) where
  -- What came of what was run in the scope, or the exception it threw.
  result : Except Exception α
  entering : ScopeSwitch
  restoring : ScopeSwitch

/-
> "I think it actually might make sense to *not* magically jump scopes."

So `x` is run in the scope reached, whatever the divergences.
-/
-- Runs `x`, such as elaborating a command, in the scope `target`, as far as it can be reached, and
-- restores the scope stack. Scopes are ended up to the first which can be extended to `target` with
-- no divergences but those `tolerance` allows, or which cannot be avoided anyway (see
-- `ScopeCapsule.isAncestorOf`). This assumes that `x` leaves the scopes as they are.
def runInScope {α} (target : ScopeCapsule) (x : CommandElabM α)
    (tolerance := Tolerance.default) (modifiersFirst := true) : CommandElabM (InScopeResult α) := do
  let start ← captureStack
  -- > "Roll back the current scope until we find a valid ancestor to the current scope capsule to
  -- > some tolerance, capturing the stack capsule `rolledBack` along the way."
  let (rolledBack, ancestor) ← captureStackUntil (·.isAncestorOf target · tolerance)
  -- > "Construct the stack capsule `branchInto` that gets us from that ancestor to the targeted
  -- > scope capsule; collect any divergences"
  let (branch, branchDivergences) := ancestor.branchInto target modifiersFirst
  -- > "Construct the `end`s for the rolled back stack capsule" and "execute those"
  let endsBefore := rolledBack.toEnds
  endsBefore.forM (elabCommand ·)
  -- > "Convert `branchInto` into a command (component?) sequence, setting up the lean state for our
  -- > command; collect any divergences"
  let (stepsBefore, divergencesBefore) ← branch.toSteps (mayOpenMore := tolerance.extraOpens)
  let entering := {
    ends := endsBefore, steps := stepsBefore
    divergences := branchDivergences ++ divergencesBefore }
  -- > "elaborate our command; for now, assume it does not modify scopes [...]; continue whether it
  -- > succeeds or fails."
  let stackBefore ← captureStack
  let result ← try Except.ok <$> x catch e => pure (.error e)
  let changesScopes := (← captureStack) != stackBefore
  -- > "Construct the `end`s for the `branchInto` stack capsule and execute them"
  let endsAfter := branch.toEnds
  endsAfter.forM (elabCommand ·)
  -- > "Convert the `rolledBack` stack capsule into a command (component?) sequence in this lean
  -- > state; collect any divergences"
  let (stepsAfter, divergencesAfter) ← rolledBack.toSteps
  -- What the command did is often undone anyway, by ending the scope it was in.
  let isUndone := !changesScopes || (← captureStack) == start
  let restoring := {
    ends := endsAfter, steps := stepsAfter
    divergences := (if isUndone then #[] else #[.commandChangesScopes]) ++ divergencesAfter }
  -- > "Return divergences and any elaboration errors."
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
    | .declareVariable v | .changeVariable v _ => (v.id?.map (·.2.raw)).getD v.srcDecl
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
