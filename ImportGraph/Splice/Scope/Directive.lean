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

namespace Scope

/-- A constructed component of a command plus how it changed a scope stack, and any (non-error) messages it logged. Note that this should only be constructed for commands which do not fail. -/
structure Directive where
  /-- A component of a command. E.g., instead of `open A B C`, this might just contain `A` for
  `open`.-/
  component : CommandComponent
  /-- The observed changes to the scope stack due to (only) this command. -/
  effect : Array StackChange
  /-- Messages logged. Note that this does not include error messages, since then the `Directive` would not have been constructed. -/
  messages : Array Message := #[]

/-- The extra `ScopeChange`s in `divergences` that came from the directive `dir`.  -/
def Directive.extra (dir : Directive) (divergences : Array Divergence) : Array ScopeChange :=
  divergences.filterMap fun
    | .extra change => if dir.effect.contains (.modify change) then some change else none
    | _ => none

/-- Why we might fail to produce a directive. -/
inductive Directives.Failure.Reason where
  /-- This cannot be written in source code. -/
  | noSurfaceSyntax
  /-- `command` logs an error. -/
  | hasError (command : Command) (messages : Array Message)
  /--`command` does something else (too). -/
  | otherEffect (command : Command) (effect : Array ScopeChange)

/-- A change we cannot produce from the current state (given our repertoire of standard surface
commands). -/
structure Directives.Failure where
  change : StackChange
  reason : Directives.Failure.Reason

/-- A sequence of command components changing one (ambient) scope (stack) into another. -/
structure Directives where
  /-- The directives in reverse order, in a `List` instead of `Array` so they can (hypothetically)
  be rearranged. Use `Directives.push` to add a directive, since it affects failures. -/
  revDirectives : List Directive
  /-- Failures that couldn't be resolved. -/
  failures : List Directives.Failure

namespace Directives

def empty : Directives := ⟨[], []⟩

instance : Inhabited Directives := ⟨empty⟩

/-- The directives in the order they should be taken during elaboration. -/
def toList (dirs : Directives) : List Directive := dirs.revDirectives.reverse

-- So a failure which `dir` may influence is forgotten, and the change is tried again.
def push (dirs : Directives) (dir : Directive) : Directives where
  revDirectives := dir :: dirs.revDirectives
  failures := dirs.failures.filter fun failure =>
    !dir.effect.any (·.mayInfluence failure.change)

def fail (dirs : Directives) (change : StackChange) (reason : Failure.Reason) : Directives :=
  { dirs with failures := { change, reason } :: dirs.failures }

def failure? (dirs : Directives) (change : StackChange) : Option Failure :=
  dirs.failures.find? (·.change == change)

-- The failure which left us with this divergence, if one did.
def failureFor? (dirs : Directives) : Divergence → Option Failure
  | .missing change => dirs.failure? (.modify change)
  | _ => none

-- Whether these directives say why there is this divergence: something is missing since we failed
-- to get it, or extra since one of the directives did it.
def explains (dirs : Directives) (divergence : Divergence) : Bool :=
  (dirs.failureFor? divergence).isSome ||
    dirs.revDirectives.any fun dir => !(dir.extra #[divergence]).isEmpty

private def isWorthTrying (dirs : Directives) (change : ScopeChange) : Bool :=
  (dirs.failure? (.modify change)).isNone

-- The commands for these directives, coalesced where possible, each with the directives it takes.
def coalesce (dirs : Directives) : List (Command × List Directive) :=
  dirs.toList.splitBy (·.component.canCoalesce ·.component) |>.filterMap fun joined =>
    return (← CommandComponent.join? (joined.map (·.component)), joined)

def commands (dirs : Directives) : Array Command := dirs.coalesce.toArray.map (·.1)

-- Tries to make `change` on the way from the scope `reached`, which is the current one, to
-- `target`. If this fails, the Lean state is as before.
private def tryChange (dirs : Directives) (reached target : ScopeCapsule) (mayOpenMore : Bool)
    (change : ScopeChange) : CommandElabM Directives := do
  let start ← get
  let some component := change.toComponent? start.env reached target mayOpenMore
    | return dirs.fail (.modify change) .noSurfaceSyntax
  let some command := component.toCommand? | return dirs.fail (.modify change) .noSurfaceSyntax
  let (isKept, messages) ← elabObservingMessages command
  unless isKept do return dirs.fail (.modify change) (.hasError command messages)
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
    return dirs.fail (.modify change) (.otherEffect command effect)
  return dirs.push { component, effect := effect.map .modify, messages }

-- Makes the changes from the current scope to `target`, as far as possible. This terminates, since
-- each time, either there is less left to do, or one thing less is worth trying.
--
-- This could be better: a change which failed is tried again after later directives, but not before
-- earlier ones, though one of them might be in its way. That would take going back to an earlier
-- state and redoing the directives since, which is not worth it until we know of a case for it.
private partial def approach (dirs : Directives) (target : ScopeCapsule) (mayOpenMore : Bool) :
    CommandElabM Directives := do
  let reached ← getScopeCapsule
  let some change := (reached.changesTo target).find? fun change =>
    reached.isReadyFor change && dirs.isWorthTrying change | return dirs
  approach (← dirs.tryChange reached target mayOpenMore change) target mayOpenMore

end Directives

-- Enters the scope of `header`. If this fails, the Lean state is as before.
private def Directives.enter (dirs : Directives) (header : ScopeHeader) :
    CommandElabM Directives := do
  let outer ← getScopeCapsule
  let component := CommandComponent.enter header
  let some command := component.toCommand? | return dirs.fail (.enter header) .noSurfaceSyntax
  let (isKept, messages) ← elabObservingMessages command
  unless isKept do return dirs.fail (.enter header) (.hasError command messages)
  let changes := outer.changesTo (← getScopeCapsule)
  return dirs.push { component, messages, effect := #[.enter header] ++ changes.map .modify }

end Scope

open Scope in
-- Enters the scopes of `stack` from the current scope, leaving Lean's state there. Returns the
-- directives this took, and `stack` as it turned out: with the scope we reached for each of its
-- elements (even if it could not be entered). If `mayOpenMore`, more namespaces may be opened,
-- where that reads better (see `Tolerance.addedOpens`).
def StackCapsule.toDirectives (stack : StackCapsule) (mayOpenMore := false) :
    CommandElabM (Directives × StackCapsule) := do
  let mut dirs := Directives.empty
  let mut reached := #[]
  for { header, scope } in stack.elements do
    dirs ← (← dirs.enter header).approach scope mayOpenMore
    reached := reached.push { header, scope := ← getScopeCapsule }
  return (dirs, { elements := reached.toList })

/-! ## Messages -/

-- What `command` does beyond what it is for.
def alsoToMessageData (command : Command) (extra : List ScopeChange) : MessageData :=
  let opened := extra.filterMap fun | .open d => some d | _ => none
  let activated := extra.filterMap fun | .activate ns => some ns | _ => none
  if opened.length == extra.length then m!"`{command}` also opens: {opened}"
  else if activated.length == extra.length then m!"`{command}` also activates: {activated}"
  else m!"`{command}` also does{indentD (m!"\n".joinSep (extra.map toMessageData))}"

end ImportGraph.Splice
