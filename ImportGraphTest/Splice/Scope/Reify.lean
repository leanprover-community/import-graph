/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope

/-! # Tests for `#scope` and `#scope?` -/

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
