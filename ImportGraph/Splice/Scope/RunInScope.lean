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
import ImportGraph.Splice.Scope.Capsule.Syntax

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

TODO: what the command does to the scopes is not undone (see `Divergence.scopesDiffer`). To
do so, one would capture the stack again after the command, and work out how to get from there to
the one at first, instead of ending the scopes entered. For now, some of the `end`s may fail then
(see `Divergence.notEnded`).
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph ImportGraph.Splice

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
  divergences : Array LocatedDivergence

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

-- Ends the scopes of `stack`. Returns the commands which did so, and the divergences for those
-- which failed.
private def elabEnds (stack : StackCapsule) :
    CommandElabM (Array Command × Array LocatedDivergence) := do
  let mut ends := #[]
  let mut divergences := #[]
  for command in stack.toEnds do
    -- `end` only logs errors.
    let (isKept, _) ← elabObservingMessages command
    if isKept then ends := ends.push command else
      divergences := divergences.push
        { divergence := .notEnded command (captureScopeHeader? (← getScopes)) }
  return (ends, divergences)

-- How the stack `reached` in the end differs from `target`, each being given with its root scope.
-- The first `numKept` scopes of `target` were never left.
private def stackDivergences (reached target : StackCapsule × ScopeCapsule) (numKept : Nat) :
    Array LocatedDivergence := Id.run do
  let headers (stack : StackCapsule × ScopeCapsule) := stack.1.elements.map (·.header)
  let compare (reached target : ScopeCapsule) := reached.divergencesFrom target (start := reached)
  let mut divergences : Array LocatedDivergence :=
    (compare reached.2 target.2).map ({ divergence := ·, location := .command none })
  unless headers reached == headers target do
    divergences := divergences.push
      { divergence := .scopesDiffer (headers reached) (headers target) }
  let mut i := 0
  for element in reached.1.elements, element' in target.1.elements do
    -- From here on, these are not the same scopes.
    unless element.header == element'.header do break
    let location := if i < numKept then .command element' else .entering element'
    for divergence in compare element.scope element'.scope do
      unless divergences.any (·.divergence.covers divergence) do
        divergences := divergences.push { divergence, location }
    i := i + 1
  return divergences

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
  let (endsBefore, endDivergencesBefore) ← elabEnds rolledBack
  -- Convert `branch` into a command sequence and execute them
  let (stepsBefore, divergencesBefore) ← branch.toSteps (mayOpenMore := tolerance.addedOpens)
  let entering := {
    ends := endsBefore, steps := stepsBefore
    divergences := branchDivergences.map ({ divergence := · }) ++ endDivergencesBefore
      ++ divergencesBefore }
  -- Run our command.
  let result ← try Except.ok <$> x catch e => pure (.error e)
  -- Construct the `end`s for the `branch` stack capsule and execute them
  let (endsAfter, endDivergencesAfter) ← elabEnds branch
  -- Convert the `rolledBack` stack capsule into commands
  let (stepsAfter, divergencesAfter) ← rolledBack.toSteps
  -- See if we successfully returned to the original scope stack
  let final := stackDivergences (← captureStack) start
    (numKept := start.1.elements.length - rolledBack.elements.length)
  -- `final` knows which scope a divergence comes from, but `divergencesAfter` why something could
  -- not be restored.
  let divergencesAfter := (endDivergencesAfter ++ divergencesAfter).filter fun d =>
    !final.any fun d' => d'.divergence.covers d.divergence &&
      (d'.location matches .command _ || !d.divergence matches .missing ..)
  let divergencesAfter := divergencesAfter ++ final.filter fun d =>
    !divergencesAfter.any (·.divergence.covers d.divergence)
  let restoring := {
    ends := endsAfter, steps := stepsAfter
    divergences := divergencesAfter }
  return { result, entering, restoring }

/-! ## Messages -/

-- The parts of the scope specification `spec` which ask for a change, for entering a scope, or for
-- what a divergence is about, if any.
private structure Locations where
  change? : ScopeChange → Option Syntax
  header? : ScopeHeader → Option Syntax
  divergence? : Divergence → Option Syntax

private def locationsIn? (spec : TSyntax ``scopeStx) : Option Locations := do
  let `(scopeStx| $[$section? section]? $[universe $universes?*]? $[namespace $namespace?]?
      $[$opens?]? $[$openScoped?]? $[$setOptions?]? $[$variables?]?) := spec | none
  -- A variable in scope may come from elsewhere, so we look for the one specified.
  let variable? (v : ScopeCapsule.Var) : Option Syntax := do
    (← ScopeCapsule.Var.ofSyntax? (← variables?)).find? (·.isLike v) |>.map (·.ref)
  let change? : ScopeChange → Option Syntax
    -- If a universe is given twice, it is the second which cannot be declared.
    | .declareUniverse u => do (← universes?).findRev? (·.getId == u)
    | .open d => do Lean.OpenDecl.findSyntax? d (← opens?)
    | .activate ns => do Lean.OpenDecl.findScopeSyntax? ns (← openScoped?)
    | .setOption k _ => do Lean.Options.findKeySyntax? k (← setOptions?)
    | .declareVariable v | .changeVariable v _ => variable? v
  let header? : ScopeHeader → Option Syntax
    | .namespace _ => namespace?.map (·.raw)
    | .section .. => section?.map (·.raw)
  let divergence? : Divergence → Option Syntax
    | .missing change _ => change? change
    | .missingModifiers _ | .extraModifiers _ => section?.map (·.raw)
    | .namespaceDiffers .. => namespace?.map (·.raw)
    | .universeOrder .. => universes?.map (mkNullNode ·)
    | .variableOrder .. => variables?.map (·.raw)
    | .variableShadowed v _ => variable? v
    | .notEntered header _ => header? header
    -- These are not specified.
    | .preexisting _ | .added .. | .notEnded .. | .scopesDiffer .. => none
  return { change?, header?, divergence? }

-- What to log about a switch: the divergences, but for those which `tolerance` allows (unless
-- they are only informative), and what the commands logged. If the scope to go to is that of
-- `spec?`, each message comes with the part of `spec?` it concerns, or else all of it. If there is
-- no `spec?`, we go back to the stack there was at first. Then there is nothing to point to, so the
-- messages say what they are about.
def ScopeSwitch.messages (switch : ScopeSwitch) (tolerance : Tolerance)
    (spec? : Option (TSyntax ``scopeStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let locations? := spec? >>= locationsIn?
  let whole? := spec?.map (·.raw)
  let scope (element? : Option StackCapsule.Element) : MessageData :=
    element?.elim m!"the outermost scope" (·.toMessageData)
  -- If there is nothing to point to, a note on where a message comes from, and on `what?` it is
  -- about.
  let note (location : LocatedDivergence.Location) (what? : Option MessageData) : MessageData :=
    let what := what?.elim m!"" fun what => m!", for{indentD what}"
    if spec?.isSome then m!"" else match location, what? with
      | .entering element, _ =>
        .note m!"[DRAFT] This is from restoring {element.toMessageData}{what}"
      | .command element?, _ =>
        .note m!"[DRAFT] The command changed this in {scope element?}, which is not (yet) \
          undone{what}"
      | .whole, some _ => .note m!"[DRAFT] This is from restoring the scope{what}"
      | .whole, none => m!""
  let mut messages := #[]
  for step in switch.steps.toList do
    let ref? := do
      let locations ← locations?
      step.effect.findSome? fun
        | .inScope change => locations.change? change
        | .enter header => locations.header? header
    for msg in step.messages do
      messages := messages.push (ref? <|> whole?, msg.severity,
        msg.data ++ note .whole (step.component.toCommand?.map toMessageData))
  let divergences := switch.divergences.filter fun { divergence, .. } =>
    !tolerance.allows divergence || divergence matches .universeOrder ..
  -- What should not be there is reported together for each scope.
  let surplus := divergences.toList.filterMap fun { divergence, location } =>
    divergence.surplus?.map ((location, ·))
  for sameScope in surplus.splitBy (·.1 == ·.1) do
    let some (location, _) := sameScope.head? | continue
    let data := indentD (m!"\n".joinSep (sameScope.map (·.2)))
    let data := match spec?, location with
      | some _, _ => m!"The scope entered also has the following, which the scope specification \
          lacks, and which cannot be removed by ending scopes:{data}"
      | none, .command element? => m!"[DRAFT] The command adds the following to {scope element?}, \
          which is not (yet) undone:{data}"
      | none, _ => m!"The scope stack is restored but for the following, which cannot be removed \
          by ending scopes:{data}{note location none}"
    messages := messages.push (whole?, .warning, data)
  -- So is what else a single command did.
  let added := divergences.toList.filterMap fun { divergence, location } =>
    if let .added change command? := divergence then some ((location, command?), change) else none
  for sameCommand in added.splitBy (·.1 == ·.1) do
    let some ((location, command?), _) := sameCommand.head? | continue
    messages := messages.push (whole?, .warning,
      Divergence.addedToMessageData command? (sameCommand.map (·.2)) ++ note location none)
  for { divergence, location } in divergences do
    if divergence.surplus?.isSome || divergence matches .added .. then continue
    let ref? := do (← locations?).divergence? divergence
    -- Only Lean's messages do not say what they are about.
    let what? := match divergence with
      | .missing _ (.rejected command _) => some m!"{command}"
      | _ => none
    for (severity, data) in divergence.toMessages do
      messages := messages.push (ref? <|> whole?, severity, data ++ note location what?)
  return messages

end ImportGraph.Splice.Scope
