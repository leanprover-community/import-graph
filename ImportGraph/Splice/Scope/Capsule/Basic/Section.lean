module

open Lean Meta Elab Command

public section

namespace ImportGraph.Splice

/-- An intermediate representation of a scope's section modifiers that may be more easily operated
on than syntax. Just the modifiers that may appear on `section`. -/
structure ScopeCapsule.Section where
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
@[inline] def ScopeCapsule.Section.isModified (s : ScopeCapsule.Section) :=
  s.isPublic || s.isExposed || s.isMeta || s.isNoncomputable

/-- Whether the section has not been modified from the default section (i.e. not `meta`,
not `public`, not `@[expose]`d, and not `noncomputable`). -/
@[inline] def ScopeCapsule.Section.isUnmodified (s : ScopeCapsule.Section) :=
  !s.isModified

def ScopeCapsule.Section.le (s₁ s₂ : ScopeCapsule.Section) : Bool :=
  s₁.isExposed ≤ s₂.isExposed
    && s₁.isPublic ≤ s₂.isPublic
    && s₁.isNoncomputable ≤ s₂.isNoncomputable
    && s₁.isMeta ≤ s₂.isMeta

instance : LE ScopeCapsule.Section := ⟨(·.le ·)⟩

def ScopeCapsule.Section.union (s₁ s₂ : ScopeCapsule.Section) : ScopeCapsule.Section where
  isNoncomputable := s₁.isNoncomputable || s₂.isNoncomputable
  isPublic := s₁.isPublic || s₂.isPublic
  isMeta := s₁.isMeta || s₂.isMeta
  isExposed := s₁.isExposed || s₂.isExposed

instance : Union ScopeCapsule.Section := ⟨(·.union)⟩

def ScopeCapsule.Section.inter (s₁ s₂ : ScopeCapsule.Section) : ScopeCapsule.Section where
  isNoncomputable := s₁.isNoncomputable && s₂.isNoncomputable
  isPublic := s₁.isPublic && s₂.isPublic
  isMeta := s₁.isMeta && s₂.isMeta
  isExposed := s₁.isExposed && s₂.isExposed

instance : Inter ScopeCapsule.Section := ⟨(·.inter)⟩

private local instance : SDiff Bool where
  sdiff b₁ b₂ := b₁ && !b₂

def ScopeCapsule.Section.sdiff (s₁ s₂ : ScopeCapsule.Section) : ScopeCapsule.Section where
  isNoncomputable := s₁.isNoncomputable \ s₂.isNoncomputable
  isPublic := s₁.isPublic \ s₂.isPublic
  isMeta := s₁.isMeta \ s₂.isMeta
  isExposed := s₁.isExposed \ s₂.isExposed

instance : SDiff ScopeCapsule.Section := ⟨(·.sdiff)⟩
