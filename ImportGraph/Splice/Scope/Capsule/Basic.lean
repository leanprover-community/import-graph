/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Name
public import Lean.Elab.Declaration
public import ImportGraph.Splice.Scope.Capsule.Basic.Section
public import ImportGraph.Splice.Scope.Capsule.Basic.Var

/-!
# `ScopeCapsule`

This file defines a portable internal format for scopes that is less sensitive to the precise
state of `Scope` and can be more easily manipulated than the bare reified scope syntax.
-/

open ImportGraph Lean Meta Elab Command

public section

namespace ImportGraph.Splice

/-- An intermediate representation of a scope that may be more easily operated on than syntax. -/
structure ScopeCapsule extends ScopeCapsule.Section where
  /-- `universe`s. Inherited from `Scope`. -/
  levelNames : List Name := []
  /-- Current `namespace`. Inherited from `Scope`. -/
  currNamespace : Name := .anonymous
  /-- Current `open`s. Inherited from `Scope`. -/
  openDecls : List OpenDecl := []
  /-- Current open scopes, created by `open scoped`, `open`, and `namespace`.
  Note that we only reify the *extra* open scopes (disregarding `open` and `namespace`) into syntax
  for compactness. -/
  activeScopes : NameSet := ∅
  /-- Current options set by the user, either in the current file or in the lakefile. Like `opts`
  in `Scope` but excludes internal `Option`s. -/
  userOpts : Options := ∅
  /-- Expanded `variable` syntax, plus `include`d and `omit`ted status. Note that a single binder/
  `varDecl` from the `Scope` may produce several variables, and hence several `varUIds` in the
  `Scope`. Each variable produced corresponds to a `Var`. -/
  vars : Array ScopeCapsule.Var := #[]
  -- TODO: we may need a separate include/omit store, or another flag in `Var`, to account for
  -- newly-included vars.

-- TODO: move to Diff.

/-- The longest common prefix of two names. -/
def Lean.Name.commonPrefix (n₁ n₂ : Name) : Name :=
  Elab.Command.findCommonPrefix [n₁, n₂]

scoped instance : Inter Name := ⟨Lean.Name.commonPrefix⟩

/-- The suffix of `n₁` after the common prefix with `n₂`. -/
def Lean.Name.sdiff (n₁ n₂ : Name) : Name :=
  n₁.replacePrefix (n₁ ∩ n₂) .anonymous

scoped instance : SDiff Name := ⟨Lean.Name.sdiff⟩

/-- The longest common prefix of two lists. -/
def List.commonPrefix [BEq α] : List α → List α → List α
  | a :: as, b :: bs => if a == b then a :: commonPrefix as bs else []
  | _, _ => []

/-- The suffix of `l₁` after the common prefix with `l₂`. -/
def List.sdiffByPrefix [BEq α] : List α → List α → List α
  | l₁@(a :: as), b :: bs => if a == b then sdiffByPrefix as bs else l₁
  | l₁, _ => l₁

-- The longest common suffix of two lists.
def List.commonSuffix [BEq α] (l₁ l₂ : List α) : List α :=
  (commonPrefix l₁.reverse l₂.reverse).reverse

-- `l₁` without its longest common suffix with `l₂`. For lists which grow at the front, such as a
-- scope's `levelNames` and `openDecls`, this is what `l₁` added to `l₂`.
def List.sdiffBySuffix [BEq α] (l₁ l₂ : List α) : List α :=
  l₁.take (l₁.length - (commonSuffix l₁ l₂).length)

/-- The intersection of two lists as sets, preserving the order of the first one. Does not
deduplicate. -/
abbrev List.inter [BEq α] (l₁ l₂ : List α) : List α :=
  l₁.filter l₂.contains

/-- The elements of `l₁` not in `l₂`. Does not deduplicate. -/
abbrev List.sdiff [BEq α] (l₁ l₂ : List α) : List α :=
  l₁.filter (!l₂.contains ·)

/-- The intersection of two lists as sets, preserving the order of the first one. Does not
deduplicate. -/
abbrev Array.inter [BEq α] (a₁ a₂ : Array α) : Array α :=
  a₁.filter a₂.contains

/-- The elements of `a₁` not in `a₂`. Does not deduplicate. -/
abbrev Array.sdiff [BEq α] (a₁ a₂ : Array α) : Array α :=
  a₁.filter (!a₂.contains ·)

/-- The option settings in both `opts₁` and `opts₂`. Only counts an option setting as occurring in
both if it has the same value in both. -/
def Lean.Options.inter (opts₁ opts₂ : Options) : Options := Id.run do
  let mut inter := ∅
  for (opt, val) in opts₁ do
    if opts₂.find? opt |>.isEqSome val then
      inter := inter.insert opt val
  return inter

scoped instance : Inter Options := ⟨Lean.Options.inter⟩

/-- The elements of `opts₁` not in `opts₂`. Includes options that are set in both but are set
differently. -/
def Lean.Options.sdiff (opts₁ opts₂ : Options) : Options := Id.run do
  let mut sdiff := ∅
  for (opt, val) in opts₁ do
    unless opts₂.find? opt |>.isEqSome val do
      sdiff := sdiff.insert opt val
  return sdiff

scoped instance : SDiff Options := ⟨Lean.Options.sdiff⟩

open ImportGraph.Splice

def ScopeCapsule.inter (s₁ s₂ : ScopeCapsule) : ScopeCapsule where
  toSection := s₁.toSection ∩ s₂.toSection
  -- `levelNames` and `openDecls` grow at the front, so what they share is a common suffix.
  -- Technically, we could try to look for the longest common sublist, but this is nontrivial.
  levelNames := s₁.levelNames.commonSuffix s₂.levelNames
  currNamespace := s₁.currNamespace ∩ s₂.currNamespace
  openDecls := s₁.openDecls.commonSuffix s₂.openDecls
  activeScopes := s₁.activeScopes ∩ s₂.activeScopes
  userOpts := s₁.userOpts ∩ s₂.userOpts
  vars := s₁.vars.inter s₂.vars -- TODO: this does not handle `include`/`omit` correctly.

instance : Inter ScopeCapsule := ⟨(·.inter)⟩

-- What `s₁` adds to `s₂`, when `s₁` extends `s₂` as a scope extends the scope it was entered from:
-- the namespace suffix and section modifiers it entered with, the universes and open declarations
-- it added at the front, the scopes it activated, the options it set or changed, and the variables
-- it added at the end or whose `include`/`omit` status it changed. Then
-- `s₂.extend (s₁ \ s₂) = s₁` (see `ScopeCapsule.extend`).
def ScopeCapsule.sdiff (s₁ s₂ : ScopeCapsule) : ScopeCapsule where
  toSection := s₁.toSection \ s₂.toSection
  levelNames := s₁.levelNames.sdiffBySuffix s₂.levelNames
  currNamespace := s₁.currNamespace \ s₂.currNamespace
  openDecls := s₁.openDecls.sdiffBySuffix s₂.openDecls
  activeScopes := s₁.activeScopes \ s₂.activeScopes
  userOpts := s₁.userOpts \ s₂.userOpts
  vars := Id.run do
    -- Variables are only added at the end, but `include`/`omit` may change for earlier ones.
    let mut vars := #[]
    for h : i in 0...s₂.vars.size do
      if let some v := s₁.vars[i]? then
        unless v == s₂.vars[i] do vars := vars.push v
    return vars ++ s₁.vars.extract s₂.vars.size

instance : SDiff ScopeCapsule := ⟨(·.sdiff)⟩

-- `s` extended by `d`, a difference as given by `ScopeCapsule.sdiff`.
-- TODO: a new variable which is intrinsically equal to an earlier one (see `Var.intrinsicEq`) is
-- taken to change that variable's `include`/`omit` status instead.
def ScopeCapsule.extend (s d : ScopeCapsule) : ScopeCapsule where
  toSection := s.toSection ∪ d.toSection
  levelNames := d.levelNames ++ s.levelNames
  currNamespace := s.currNamespace ++ d.currNamespace
  openDecls := d.openDecls ++ s.openDecls
  activeScopes := s.activeScopes ∪ d.activeScopes
  userOpts := Options.mergeBy (fun _ _ new => new) s.userOpts d.userOpts
  vars :=
    s.vars.map (fun v => (d.vars.find? (·.intrinsicEq v)).getD v)
      ++ d.vars.filter fun v => !s.vars.any (·.intrinsicEq v)
