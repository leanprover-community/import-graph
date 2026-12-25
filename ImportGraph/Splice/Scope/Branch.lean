/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Divergence

/-!
# From an ancestor to the scope targeted

> "Building up a speculative stack capsule that brings us from one (valid (unchecked)) ancestor
> scope to another, and recording divergences at the scope capsule level."

Everything here is pure: it only says where to go (`StackCapsule`), and what will not be as wanted
there (`Divergence`). How to get there is worked out in Lean, by `StackCapsule.toSteps`.
-/

public section

open Lean

namespace ImportGraph.Splice

open ImportGraph.Splice

-- `ancestor` with all added that `target` has, and how this differs from `target`: things can only
-- be added to a scope.
def ScopeCapsule.extendTo (ancestor target : ScopeCapsule) : ScopeCapsule × Array Divergence :=
  Id.run do
  -- Variables are declared after those of `ancestor`.
  let { inScope, skipped, new, .. } := alignVars ancestor.vars target.vars
  let vars := inScope.map fun
    | (v, none) => v
    | (v, some w) => { w with
      isIncluded := w.isIncluded || (v.isIncluded && !w.isOmitted)
      isOmitted := w.isOmitted || (v.isOmitted && !w.isIncluded) }
  let levelNames :=
    target.levelNames.filter (!ancestor.levelNames.contains ·) ++ ancestor.levelNames
  let mut userOpts := ancestor.userOpts
  for (k, v) in target.userOpts do userOpts := userOpts.insert k v
  let extended : ScopeCapsule := {
    toSection := ancestor.toSection ∪ target.toSection
    levelNames, userOpts
    currNamespace := if ancestor.currNamespace.isPrefixOf target.currNamespace then
      target.currNamespace else ancestor.currNamespace
    openDecls :=
      (target.openDecls.filter (!ancestor.openDecls.contains ·)).reverse.eraseDups.reverse
        ++ ancestor.openDecls
    activeScopes := ancestor.activeScopes ∪ target.activeScopes
    vars := vars ++ skipped ++ new }
  let divergences := extended.divergencesFrom target
  -- The name of a variable which `target` has must still refer to it.
  let isShadowed := inScope.mapIdx (fun i (v, w?) => w?.isSome && v.name?.isSome &&
    (inScope.drop (i + 1)).any fun (v', w'?) => w'?.isNone && v'.name? == v.name?) |>.any id
  if isShadowed && !divergences.any (· matches .variableOrder ..) then
    return (extended, divergences.push (.variableOrder extended.vars target.vars))
  return (extended, divergences)

-- Whether `scope` can be extended to `target` with only such divergences as `tolerance` allows, or
-- as remain even if every scope up to `root` is ended, as there is no use in ending any for those.
def ScopeCapsule.isAncestorOf (scope target root : ScopeCapsule) (tolerance : Tolerance) : Bool :=
  scope.currNamespace.isPrefixOf target.currNamespace &&
    let unavoidable := (root.extendTo target).2
    (scope.extendTo target).2.all fun d => tolerance.allows d || unavoidable.any d.isLike

-- The scopes to enter from `ancestor` to get to `target`, and the divergences this leaves.
def ScopeCapsule.branchInto (ancestor target : ScopeCapsule) (modifiersFirst := true) :
    StackCapsule × Array Divergence := Id.run do
  let (extended, divergences) := ancestor.extendTo target
  -- > "We can also decide if we want section modifiers first or the namespace first, for example."
  let mut headers : List ScopeHeader :=
    extended.currNamespace.replacePrefix ancestor.currNamespace .anonymous |>.components.filterMap
      fun | .str _ part => some (.namespace part) | _ => none
  let modifiers := extended.toSection \ ancestor.toSection
  if modifiers.isModified then
    headers := if modifiersFirst then .section none modifiers :: headers
      else headers ++ [.section none modifiers]
  -- > "we can determine if we need an extra `section` element in our stack capsule in order to make
  -- > a modification to a scope endable."
  if headers.isEmpty && ancestor != extended then headers := [.section none {}]
  let mut elements := []
  let mut scope := ancestor
  for header in headers do
    scope := match header with
      | .namespace part => scope.enterNamespace part
      | .section _ modifiers => { scope with toSection := scope.toSection ∪ modifiers }
    elements := { header, scope } :: elements
  -- All the rest is done in the last scope entered.
  if let last :: outer := elements then elements := { last with scope := extended } :: outer
  return ({ elements := elements.reverse }, divergences)

end ImportGraph.Splice
