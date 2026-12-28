/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope

/-! # Tests for `#scope` -/

/-! ## `#scope` and `#scope?` -/

namespace Foo.Bar
open Lean Elab
open scoped Std
universe u
variable {α : Type u} (x : α)
set_option pp.proofs true

-- `#scope` suggests the reified current scope.
/--
info: Try this:
  [apply] #scope
    universe u
    namespace Foo.Bar
    open @Lean @Lean.Elab
    open scoped @Lean.Std @Std
    set_options pp.proofs true
    variable {α : Type u} (x : α)
-/
#guard_msgs in
#scope

-- `#scope?` checks a scope specification against the current scope. (With `Lean` open,
-- `open scoped Std` activates both `Lean.Std` and `Std`.)
/--
info: Reified scope matches surrounding scope.
-/
#guard_msgs in
#scope?
  universe u
  namespace Foo.Bar
  open @Lean @Lean.Elab
  open scoped @Lean.Std @Std
  set_options pp.proofs true
  variable {α : Type u} (x : α)

-- When the specification no longer matches, `#scope?` suggests an updated one.
/--
info: Try this:
  #̵s̵c̵o̵p̵e̵?̵#̲s̲c̲o̲p̲e̲
  ̲ ̲ ̲u̲n̲i̲v̲e̲r̲s̲e̲ ̲u̲
    namespace Foo.Bar
    open @Lean ̲@̲L̲e̲a̲n̲.̲E̲l̲a̲b̲
  ̲ ̲ ̲o̲p̲e̲n̲ ̲s̲c̲o̲p̲e̲d̲ ̲@̲L̲e̲a̲n̲.̲S̲t̲d̲ ̲@̲S̲t̲d̲
  ̲ ̲ ̲s̲e̲t̲_̲o̲p̲t̲i̲o̲n̲s̲ ̲p̲p̲.̲p̲r̲o̲o̲f̲s̲ ̲t̲r̲u̲e̲
  ̲ ̲ ̲v̲a̲r̲i̲a̲b̲l̲e̲ ̲{̲α̲ ̲:̲ ̲T̲y̲p̲e̲ ̲u̲}̲ ̲(̲x̲ ̲:̲ ̲α̲)̲
-/
#guard_msgs in
#scope?
  namespace Foo.Bar
  open @Lean

end Foo.Bar

/-! ## `#scope ... in cmd` -/

namespace Foo
open Lean

-- When the specification matches the surrounding scope, the command is elaborated as usual, and we
-- suggest removing `#scope ... in`.
/--
info: The scope specification matches the surrounding scope, so it can be removed:
  #̵s̵c̵o̵p̵e̵
  ̵ ̵ ̵n̵a̵m̵e̵s̵p̵a̵c̵e̵ ̵F̵o̵o̵
  ̵ ̵ ̵o̵p̵e̵n̵ ̵@̵L̵e̵a̵n̵
  ̵i̵n̵
-/
#guard_msgs in
#scope
  namespace Foo
  open @Lean
in
def matching := 1

/--
info: Foo.matching : Nat
-/
#guard_msgs in
#check matching

-- Otherwise the command is elaborated in the specified scope, the unreification messages are logged
-- and collected in the message, and the suggestion surrounds the command with the commands which
-- enter the specified scope and those which restore this one. The message abbreviates the command.
-- TODO: test that the inserted text keeps the command exactly as written.
/--
error: Unknown namespace `Nonexistent`
---
info: Integrate this scope into the surrounding source:
  [apply] ⏎
    end Foo
    namespace Bar
    open Lean.Elab
    set_option pp.all true
    def notMatching :=
    [2 more lines...]
    end Bar
    namespace Foo
    open Lean

▼ Messages produced while attempting integration (1)
  error: Unknown namespace `Nonexistent`
-/
#guard_msgs in
#scope
  namespace Bar
  open @Lean.Elab @Nonexistent
  set_options pp.all true
in
def notMatching :=
  -- a comment
  1   +   1

/--
info: Bar.notMatching : Nat
-/
#guard_msgs in
#check Bar.notMatching

-- The surrounding scope is restored afterwards.
/--
info: Reified scope matches surrounding scope.
-/
#guard_msgs in
#scope?
  namespace Foo
  open @Lean

-- Without a specification, we suggest one, and the command is still elaborated.
/--
info: Try this:
  [apply] #scope
    namespace Foo
    open @Lean
  in
-/
#guard_msgs in
#scope in
def noSpecification := 1

/--
info: Foo.noSpecification : Nat
-/
#guard_msgs in
#check noSpecification

section
-- The command can use the specified variables.
/--
info: Integrate this scope into the surrounding source:
  [apply] ⏎
    section
    variable (n : Nat)
    theorem usesVaria...
    end
-/
#guard_msgs in
#scope
  namespace Foo
  open @Lean
  variable (n : Nat)
in
theorem usesVariable : n = n := rfl

/--
info: Foo.usesVariable (n : Nat) : n = n
-/
#guard_msgs in
#check usesVariable

-- What the specified scope added is removed afterwards: here, by a `section` around it.
/--
info: Try this:
  [apply] #scope
    namespace Foo
    open @Lean
-/
#guard_msgs in
#scope
end

end Foo

-- What the scope has beyond the specification does not concern any part of the latter, so it is only
-- in the message with the suggestion.
section
variable (m : Nat)
/--
info: Integrate this scope into the surrounding source:
  [apply] ⏎
    section
    variable (n : Nat)
    theorem withExtra...
    end

▼ Messages produced while attempting integration (1)
  info: The entered scope has the following unintended parts:
    variable (m : Nat)
-/
#guard_msgs in
#scope variable (n : Nat) in
theorem withExtra : n = n := rfl
end

-- There is no variable `1`.
/-- error: Malformed scope specification -/
#guard_msgs in
#scope variable (n : Nat) include 1 in
#check 1
