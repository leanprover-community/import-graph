/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic.Var
public import ImportGraph.Splice.Scope.Capsule.Parser

import ImportGraph.Splice.Scope.Capsule.Capture.Var
import ImportGraph.Splice.Scope.Capsule.Syntax.Var
import ImportGraph.Lean.Message

/-! # Unreifying variables -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

namespace Scope

inductive UnreifiedVar where
  -- `msgs` are the (non-error) messages from adding the variable.
  | added (stx : TSyntax ``Parser.Command.variable) (msgs : Array Message)
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.variable)
    (msgs : Array Message)

end Scope

open Scope in
-- Adds `v` to the current scope with its own `variable` command, ignoring its `include`/`omit`
-- status.
def ScopeCapsule.Var.unreify (v : ScopeCapsule.Var) :
    CommandElabM UnreifiedVar := do
  let some stx ← ScopeCapsule.Var.toVariableSyntax? #[v] | return .inexpressible
  let (kept, msgs) ← elabObservingMessages stx
  return if kept then .added stx msgs else .elabFailed stx msgs

namespace Scope

structure UnreifiedVars where
  variableCmd? : Option (TSyntax ``Parser.Command.variable) := none
  includeCmd? : Option (TSyntax ``Parser.Command.include) := none
  omitCmd? : Option (TSyntax ``Parser.Command.omit) := none
  -- One for each target variable not already present, in order.
  results : Array (ScopeCapsule.Var × UnreifiedVar) := #[]
  -- Messages from `include`, `omit`, and (unexpected) failures of the combined `variable` command.
  msgs : Array Message := #[]
  unwantedPreexistingVars : Array ScopeCapsule.Var := #[]
  /-- If the variables have a new relative order, `some newOrder`. -/
  newOrder? : Option (Array ScopeCapsule.Var) := none
  -- TODO: unwanted preexisting includes/omits

/--
Adds the variables in `tgtVars` which are not already present in the current scope, then
`include`s and `omit`s variables as `tgtVars` specifies. Produces and elaborates the corresponding
`variable`, `include` and `omit` commands.

Variables in the current scope that are not in `tgtVars` are retained and recorded in
`unwantedPreexistingVars`.
-/
def unreifyVars (tgtVars : Array ScopeCapsule.Var) : CommandElabM UnreifiedVars := do
  let currentVars := (← getScope).toVars
  let newVars := tgtVars.filter fun v => !currentVars.any v.intrinsicEq
  let s ← get
  -- Add the new variables one at a time behind the scenes, so that one which fails does not
  -- prevent the rest from being added. Later variables may depend on earlier ones.
  let results ← newVars.mapM fun v => return (v, ← v.unreify)
  let addedVars := results.filterMap fun
    | (v, .added ..) => some v
    | _ => none
  -- Then add those which succeeded with a single `variable` command, which coalesces binders where
  -- possible (so that e.g. `(x y : Nat)` stays as it is).
  set s
  let (variableCmd?, variableMsgs) ← elabObservingMessages? <|←
    ScopeCapsule.Var.toVariableSyntax? addedVars
  -- Each variable's messages are in `results` already, so we only keep these if the combined
  -- command unexpectedly failed.
  let variableMsgs := if variableCmd?.isSome then #[] else variableMsgs
  -- The target variables which are present but do not have the right `include`/`omit` status (`==`)
  -- still need `include` or `omit`. Those which could not be added cannot be `include`d or
  -- `omit`ted.
  -- TODO: when a name is shadowed, `include` resolves it to the first variable with that name, and
  -- `omit` to all of them, so these may not act on the intended variable.
  let vars := (← getScope).toVars
  -- TODO: not sure about this `BEq` instance. Maybe spelling it out would be better.
  -- And/or maybe partititioning up front might be better to avoid any weirdness
  let needsIncludeOrOmit := tgtVars.filter fun v => !vars.contains v && vars.any v.intrinsicEq
  let (includeCmd?, includeMsgs) ←
    elabObservingMessages? <|← ScopeCapsule.Var.toRawIncludeSyntax? needsIncludeOrOmit
  let (omitCmd?, omitMsgs) ←
    elabObservingMessages? <|← ScopeCapsule.Var.toRawOmitSyntax? needsIncludeOrOmit
  let newOrder := vars.filter fun v => tgtVars.any v.intrinsicEq
  return {
    variableCmd?, includeCmd?, omitCmd?, results, msgs := variableMsgs ++ includeMsgs ++ omitMsgs
    newOrder? := if newOrder.isEqv tgtVars (·.intrinsicEq ·) then none else some newOrder
    unwantedPreexistingVars := currentVars.filter fun v => !tgtVars.any v.intrinsicEq }

-- Messages about adding each variable, placed on its identifier (else its binder), followed by the
-- remaining messages, placed on `vars?`.
def UnreifiedVars.messages (r : UnreifiedVars) (vars? : Option (TSyntax ``reifiedVariableStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for (v, res) in r.results do
    let ref? : Option Syntax := match v.id? with
      | some (_, id) => id
      | none => v.srcDecl
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Cannot be written as `variable` syntax")
    | .elabFailed _ varMsgs | .added _ varMsgs =>
      for msg in varMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
  for msg in r.msgs do
    msgs := msgs.push (vars?, msg.severity, msg.data)
  return msgs

end Scope

end ImportGraph.Splice
