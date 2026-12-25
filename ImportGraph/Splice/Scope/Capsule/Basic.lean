/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Name
public import Lean.Elab.Declaration
public import ImportGraph.Splice.Scope.Capsule.Basic.SectionModifiers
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
structure ScopeCapsule extends SectionModifiers where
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

-- Two capsules are equal if they record the same scope. Universes and variables count in order, as
-- Lean uses it for universe parameters and arguments.
instance : BEq ScopeCapsule where
  beq s t :=
    s.toSectionModifiers == t.toSectionModifiers && s.levelNames == t.levelNames
      && s.currNamespace == t.currNamespace && s.openDecls == t.openDecls
      && Std.TreeSet.beq s.activeScopes t.activeScopes && s.userOpts == t.userOpts
      && s.vars == t.vars

end ImportGraph.Splice
