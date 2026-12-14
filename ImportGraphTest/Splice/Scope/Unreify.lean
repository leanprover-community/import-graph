/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope.Capsule.Syntax
public meta import ImportGraph.Splice.Scope.Capsule.Unreify
public meta import Lean.Elab.Command

/-! # Tests for unreifying scope specifications -/

-- Unreifies the given scope specification, logs its messages at their places in the specification,
-- and logs the commands that were elaborated and the active scopes left over. (The `open`s are
-- local to this declaration, so that the tests below start from an empty scope.)
open ImportGraph.Splice Scope Lean Elab Command in
elab "#test_unreify " stx:scopeStx : command => do
  let stx : TSyntax ``scopeStx := ⟨stx.raw⟩
  let some tgt := ScopeCapsule.ofSyntax? stx | throwUnsupportedSyntax
  let r ← tgt.unreify
  for (ref, severity, msg) in r.messages stx do Lean.logAt ref msg severity
  logInfo m!"commands: {r.commands}\nunwanted active scopes: \
    {r.unreifiedActiveScopes.unwantedPreexistingActiveScopes.toList}"

/-! ## `open` -/

-- A later target may be opened along with an earlier one: `Nat` opens both `Nat` and `Lean.Nat`.
section
/--
info: commands: [open Lean Nat]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open @Lean @Nat @Lean.Nat
end

-- `Nat` would also open `Lean.Nat`, which is not a target, so `_root_` is needed.
section
open Lean
/--
info: commands: [open _root_.Nat]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open @Lean @Nat
end

-- Each form of `open` is spelled as briefly as possible; an unknown namespace is reported where it
-- is written, and the other declarations are still opened.
section
/--
error: Unknown namespace `Nonexistent`
---
info: commands: [open Lean,
 open _root_.Nat hiding add,
 open Elab.Tactic Meta.Simp,
 open Std (HashMap),
 open _root_.Std renaming HashMap → HM]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open @Lean @Nonexistent (@Nat hiding add) @Lean.Elab.Tactic @Lean.Meta.Simp
    (HashMap → @Std.HashMap) (HM → @Std.HashMap)
end

-- Warnings, such as deprecations, do not prevent opening.
section
/--
warning: `List.beq_cons₂` has been deprecated: Use `List.beq_cons_cons` instead
---
info: commands: [open List (beq_cons₂)]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open (beq_cons₂ → @List.beq_cons₂)
end

-- `hiding` an unknown constant is an elaboration error, reported at the declaration. Its scope is
-- still activated, with `open scoped`.
section
/--
error: Unknown constant `Nat.foo`
---
info: commands: [open scoped Nat]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open (@Nat hiding foo)
end

/-! ## Active scopes -/

section
/--
error: Unknown namespace `AlsoNonexistent`
---
info: commands: [open Lean, open scoped Std]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open @Lean
  open scoped @Lean.Std @Std @AlsoNonexistent
end

-- A failed `open` is reported once, not again for the scope it implies.
section
/--
error: Unknown namespace `Nonexistent`
---
info: commands: []
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  open @Nonexistent
end

-- Leftover active scopes are measured against all target active scopes, implied ones included.
section
open scoped Std
open Nat
/--
info: commands: [open Lean]
unwanted active scopes: [Nat, Std]
-/
#guard_msgs in
#test_unreify
  open @Lean
end

/-! ## Options -/

section
/--
error: Unknown option `not.an.option`
---
info: commands: [set_option pp.proofs true, set_option autoImplicit false]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  set_options pp.proofs true, not.an.option true, autoImplicit false
end

/-! ## Universes and namespaces -/

section
/--
error: a universe level named `u` has already been declared
---
info: commands: []
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  universe u u
end

section
namespace A.B
/--
info: commands: [end B, namespace C]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  namespace A.C
end A.C
end

/-! ## Variables -/

-- Variables are added one at a time, so one which fails does not prevent the rest.
section
/--
error: failed to synthesize instance of type class
  HAdd Nat String (Sort ?u.1)

Hint: Type class instance resolution failures can be inspected with the `set_option trace.Meta.synthInstance true` command.
---
info: commands: [namespace Foo.Bar, variable (a b : Nat) {α : Type} [Inhabited α] (z : α) (h : a = b), include h]
unwanted active scopes: []
-/
#guard_msgs in
#test_unreify
  namespace Foo.Bar
  variable (x : 1 + "a") (a b : Nat) {α : Type} [Inhabited α] (z : α) (h : a = b) include 6
/--
info: a + b : Nat
-/
#guard_msgs in
#check (a + b : Nat)
#guard_msgs in
example : True := by have := h; trivial
end Foo.Bar
end
