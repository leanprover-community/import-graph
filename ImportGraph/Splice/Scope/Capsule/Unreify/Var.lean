/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic.Var

import ImportGraph.Splice.Scope.Capsule.Capture.Var
import ImportGraph.Splice.Scope.Capsule.Syntax.Var
import ImportGraph.Lean.Message

/-! # Unreifying variables -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

namespace Scope

inductive UnreifyVarResult where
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
    CommandElabM UnreifyVarResult := do
  let some stx ← ScopeCapsule.Var.toVariableSyntax? #[v] | return .inexpressible
  let (kept, msgs) ← elabObservingMessages stx
  return if kept then .added stx msgs else .elabFailed stx msgs

namespace Scope

structure UnreifyVariableResult where
  variableCmd? : Option (TSyntax ``Parser.Command.variable) := none
  includeCmd? : Option (TSyntax ``Parser.Command.include) := none
  omitCmd? : Option (TSyntax ``Parser.Command.omit) := none
  -- One for each target variable not already present, in order.
  results : Array (ScopeCapsule.Var × UnreifyVarResult) := #[]
  -- Messages from `include`, `omit`, and (unexpected) failures of the combined `variable` command.
  msgs : Array Message := #[]
  unwantedPreexistingVariables : Array ScopeCapsule.Var := #[]
  /-- If the variables have a new relative order, `some newOrder`. -/
  newOrder? : Option (Array ScopeCapsule.Var) := none
  -- TODO: unwanted preexisting includes/omits

/--
Adds the variables in `tgtVars` which are not already present in the current scope, then
`include`s and `omit`s variables as `tgtVars` specifies. Produces and elaborates the corresponding
`variable`, `include` and `omit` commands.

Variables in the current scope that are not in `tgtVars` are retained and recorded in
`unwantedPreexistingVariables`.
-/
def unreifyVariables (tgtVars : Array ScopeCapsule.Var) : CommandElabM UnreifyVariableResult := do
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
  -- Each variable's messages are in `results` already, so we only keep these if the combined command
  -- unexpectedly failed.
  let variableMsgs := if variableCmd?.isSome then #[] else variableMsgs
  -- The target variables which are present but do not have the right `include`/`omit` status (`==`)
  -- still need `include` or `omit`. Those which could not be added cannot be `include`d or
  -- `omit`ted.
  -- TODO: when a name is shadowed, `include` resolves it to the first variable with that name, and
  -- `omit` to all of them, so these may not act on the intended variable.
  let vars := (← getScope).toVars
  -- TODO: not sure about this `BEq` instance. Maybe spelling it out would be better.
  -- And/or maybe partititioning up front might be better to avoid any weirdness
  let unsettled := tgtVars.filter fun v => !vars.contains v && vars.any v.intrinsicEq
  let (includeCmd?, includeMsgs) ←
    elabObservingMessages? <|← ScopeCapsule.Var.toRawIncludeSyntax? unsettled
  let (omitCmd?, omitMsgs) ← elabObservingMessages? <|← ScopeCapsule.Var.toRawOmitSyntax? unsettled
  let newOrder := vars.filter fun v => tgtVars.any v.intrinsicEq
  return {
    variableCmd?, includeCmd?, omitCmd?, results, msgs := variableMsgs ++ includeMsgs ++ omitMsgs
    newOrder? := if newOrder.isEqv tgtVars (·.intrinsicEq ·) then none else some newOrder
    unwantedPreexistingVariables := currentVars.filter fun v => !tgtVars.any v.intrinsicEq }

end Scope

end ImportGraph.Splice
