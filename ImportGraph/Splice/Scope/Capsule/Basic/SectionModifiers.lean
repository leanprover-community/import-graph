/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

open Lean Meta Elab Command

public section

namespace ImportGraph.Splice

/-- An intermediate representation of a scope's section modifiers that may be more easily operated
on than syntax. Just the modifiers that may appear on `section`. -/
structure SectionModifiers where
  /-- `noncomputable section`. Inherited from `Scope`. -/
  isNoncomputable : Bool := false
  /-- `public section`. Inherited from `Scope`. -/
  isPublic : Bool := false
  /-- `meta section`. Inherited from `Scope`. -/
  isMeta : Bool := false
  /-- `@[expose] section`. Not inherited from `Scope`; `Scope` records this in `attrs`.
  In the future, if `Scope` uses other `attrs`, it may be reasonable to relegate this to `attrs` as
  well. -/
  isExposed : Bool := false
deriving BEq, Inhabited, Repr

/-- Whether the section has been modified from the default section (i.e. whether it is `meta`,
`public`, `@[expose]`d, or `noncomputable`). -/
@[inline] def SectionModifiers.isModified (s : SectionModifiers) :=
  s.isPublic || s.isExposed || s.isMeta || s.isNoncomputable

/-- Whether the section has not been modified from the default section (i.e. not `meta`,
not `public`, not `@[expose]`d, and not `noncomputable`). -/
@[inline] def SectionModifiers.isUnmodified (s : SectionModifiers) :=
  !s.isModified

def SectionModifiers.union (s₁ s₂ : SectionModifiers) : SectionModifiers where
  isNoncomputable := s₁.isNoncomputable || s₂.isNoncomputable
  isPublic := s₁.isPublic || s₂.isPublic
  isMeta := s₁.isMeta || s₂.isMeta
  isExposed := s₁.isExposed || s₂.isExposed

instance : Union SectionModifiers := ⟨(·.union)⟩

private local instance : SDiff Bool where
  sdiff b₁ b₂ := b₁ && !b₂

def SectionModifiers.sdiff (s₁ s₂ : SectionModifiers) : SectionModifiers where
  isNoncomputable := s₁.isNoncomputable \ s₂.isNoncomputable
  isPublic := s₁.isPublic \ s₂.isPublic
  isMeta := s₁.isMeta \ s₂.isMeta
  isExposed := s₁.isExposed \ s₂.isExposed

instance : SDiff SectionModifiers := ⟨(·.sdiff)⟩
