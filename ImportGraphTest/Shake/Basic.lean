/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

import all ImportGraph.Shake.Basic

/-!
Properties of `Needs` and `NeedsKind`. They are stated here rather than in `ImportGraph.Shake.Basic`
so that importing the tools does not export proofs.
-/

namespace ImportGraph.Shake

theorem Needs.directLe_eq_allWithKind_le :
    Needs.directLe = fun n m => n.allWithKind fun k nb => nb.le <| m.get k := by
  ext; simp [Needs.directLe, Needs.allWithKind, Needs.applyAt, NeedsKind.all, Needs.get,
    Bool.and_assoc]

namespace NeedsKind

theorem target_andThen_eq_right_target (k₁ k₂ : NeedsKind)
    (connectable : k₁.target = k₂.source) : (andThen k₁ k₂).target = k₂.target := by
  grind [target, andThen]

theorem source_andThen_eq_left_source (k₁ k₂ : NeedsKind) (wf : ¬(k₁.isExported ∧ k₁.isAll))
    (connectable : k₁.target = k₂.source) : (andThen k₁ k₂).source = k₁.source := by
  simp only [target, source] at connectable
  grind only [source, andThen]

theorem andThen_assoc (k₁ k₂ k₃ : NeedsKind) (wf₂ : ¬(k₂.isExported ∧ k₂.isAll))
    (connectable₁₂ : k₁.target = k₂.source) (connectable₂₃ : k₂.target = k₃.source) :
    (k₁.andThen k₂).andThen k₃
      (by rwa [target_andThen_eq_right_target _ _ connectable₁₂]) =
    k₁.andThen (k₂.andThen k₃) (by grind [source, target, andThen]) := by
  grind only [andThen]

end NeedsKind

end ImportGraph.Shake
