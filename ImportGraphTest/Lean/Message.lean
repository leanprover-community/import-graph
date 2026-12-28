/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Lean.Message
public meta import Lean.Elab.Command

/-! # Tests for observing messages -/

open Lean Elab Command

-- Elaborates the command with `elabWithNewMessagesAndResetThreshold`, then logs whether it was kept
-- and the messages it produced (which are not otherwise logged).
elab "#observe " strict:("strictly ")? cmd:command : command => do
  let resetThreshold := if strict.isSome then .warning else .error
  let (kept, msgs) ← ImportGraph.elabWithNewMessagesAndResetThreshold cmd resetThreshold
  logInfo m!"kept: {kept}\nmessages: {msgs.toList.map fun msg => m!"{msg.severity}: {msg.data}"}"

/--
info: kept: true
messages: []
-/
#guard_msgs in
#observe def kept := 1

/--
info: kept : Nat
-/
#guard_msgs in
#check kept

-- An error resets the state, so `reset` is not added.
/--
info: kept: false
messages: [error: Type mismatch "not a Nat" has type String but is expected to have type Nat]
-/
#guard_msgs in
#observe def reset : Nat := "not a Nat"

/--
error: Unknown identifier `reset`
-/
#guard_msgs in
#check reset

-- Warnings do not reset the state, unless the threshold is lowered.
/--
info: kept: true
messages: [warning: declaration uses `sorry`]
-/
#guard_msgs in
#observe theorem keptWithWarning : True := sorry

/--
info: kept: false
messages: [warning: declaration uses `sorry`]
-/
#guard_msgs in
#observe strictly theorem resetOnWarning : True := sorry

/--
error: Unknown identifier `resetOnWarning`
-/
#guard_msgs in
#check resetOnWarning

-- Messages reported asynchronously are returned like any others, and not also logged.
set_option Elab.async true in
/--
info: kept: true
messages: [warning: declaration uses `sorry`]
-/
#guard_msgs in
#observe theorem asyncWarning : True := by sorry
