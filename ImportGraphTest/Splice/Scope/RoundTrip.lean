/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope.Capsule.Capture
public meta import ImportGraph.Splice.Scope.Capsule.Syntax
public meta import ImportGraph.Splice.Scope.Capsule.Unreify
public meta import ImportGraph.Splice.Scope.Modify
public meta import Lean.Elab.Command

/-! # Tests for entering a scope and restoring the scope stack afterwards -/

-- Enters the given scope specification, elaborates the command, and restores the scope stack. Logs
-- the commands for entering and restoring, and whether every scope in the stack is as it was
-- (comparing headers and reified scopes).
open ImportGraph.Splice Scope Lean Elab Command in
elab "#test_round_trip " stx:scopeStx " in " cmd:command : command => do
  let stx : TSyntax ``scopeStx := ⟨stx.raw⟩
  let some tgt := ScopeCapsule.ofSyntax? stx | throwUnsupportedSyntax
  let scopeStack : CommandElabM (List (String × TSyntax ``scopeStx)) := do
    (List.zip (← getScopes) (← getEnv).activeScopesStack).mapM fun (scope, activeScopes) =>
      return (scope.header, ← (scope.capture activeScopes).toSyntax)
  let before ← scopeStack
  let r ← withUnreifyingScope' tgt (elabCommand cmd)
  let after ← scopeStack
  for (ref, severity, msg) in r.entering.messages stx ++ (← r.restoringMessages) do
    Lean.logAt ref msg severity
  let restored := before.length == after.length &&
    (List.zip before after).all fun ((h₁, s₁), (h₂, s₂)) => h₁ == h₂ && s₁.raw.structEq s₂
  logInfo m!"entering: {r.enteringCommands}\nrestoring: {r.restoringCommands}\nrestored: {restored}"

-- Entering in the same namespace adds to a scope which restoring does not end, so a `section`
-- removes what was added.
namespace Foo
/--
info: entering: [section, variable (n : Nat)]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_round_trip
  namespace Foo
  variable (n : Nat)
in
theorem usesVariable : n = n := rfl

/--
info: Foo.usesVariable (n : Nat) : n = n
-/
#guard_msgs in
#check usesVariable
end Foo

-- The ended scopes are reentered with their own contents, so that later `end`s behave as before.
namespace A
section S
open Nat
namespace B
variable (x : Nat)
/--
info: entering: [end B, end S, end A, namespace C]
restoring: [end C, namespace A, section S, open Nat, namespace B, variable (x : Nat)]
restored: true
-/
#guard_msgs in
#test_round_trip
  namespace C
in
def c := 1
end B
/--
info: Nat.succ (n : Nat) : Nat
-/
#guard_msgs in
#check succ
end S
end A

-- Sections are reentered with their modifiers.
namespace G
public meta section S
namespace H
/--
info: entering: [end H, end S, end G, namespace K]
restoring: [end K, namespace G, public meta section S, namespace H]
restored: true
-/
#guard_msgs in
#test_round_trip
  namespace K
in
def k := 1
end H
end S
end G

-- When the target namespace is an ancestor, the `section` comes after the `end`s.
namespace P.Q
/--
info: entering: [end Q, section, variable (y : Nat)]
restoring: [end, namespace Q]
restored: true
-/
#guard_msgs in
#test_round_trip
  namespace P
  variable (y : Nat)
in
theorem usesY : y = y := rfl
end P.Q

-- Namespaces entered together are reentered together.
namespace M.N
/--
info: entering: [end M.N, namespace Z]
restoring: [end Z, namespace M.N]
restored: true
-/
#guard_msgs in
#test_round_trip
  namespace Z
in
def z := 1
end M.N
