/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Stack
public import Std.Data.Iterators

/-!
# Changes to scopes

A `ScopeChange` is an atomic change to a scope. `ScopeCapsule.changesTo`
lists all the atomic changes needed to move from one scope to another.

A `StackChange` covers the same for entering a scope (but not leaving).
-/

public section

open Lean

namespace ImportGraph.Splice

open ImportGraph.Splice

namespace ScopeCapsule

/-- How the variables in one scope capsule correspond to another. Two variables can correspond only
if they are update-equivalent (see `Var.updateEq`), and the mapping must be injective (but may be
partial). -/
structure VarAlignment (source target : Array Var) where
  /-- For each variable of `source`, the index of its corresponding variable in `target`, if any. -/
  targetIdxs : Vector (Option (Fin target.size)) source.size
  /-- For each variable of `target`, the index of its corresponding variable in `source`, if any.
  This is the inverse of `targetIdxs`. -/
  sourceIdxs : Vector (Option (Fin source.size)) target.size

namespace VarAlignment

variable {source target : Array Var}

/-- The same correspondence, from `target` to `source`. -/
def symm (alignment : VarAlignment source target) : VarAlignment target source where
  targetIdxs := alignment.sourceIdxs
  sourceIdxs := alignment.targetIdxs

/-- Iterates over the variables of `source`, each with its corresponding variable in `target`, if
any. -/
@[inline, expose] def iterSourceVars (alignment : VarAlignment source target) :=
  source.iter.zip alignment.targetIdxs.iter |>.map fun (v, j?) => (v, j?.map (target[·]))

/-- Iterates over the variables of `target`, each with its corresponding variable in `source`, if
any. -/
@[inline, expose] def iterTargetVars (alignment : VarAlignment source target) :=
  target.iter.zip alignment.sourceIdxs.iter |>.map fun (w, i?) => (w, i?.map (source[·]))

/-- Iterates over the aligned variables, ignoring variables with no corresponding variable. -/
@[inline, expose] def iterAligned (alignment : VarAlignment source target) :=
  source.iter.zip alignment.targetIdxs.iter |>.filterMap fun (v, j?) => j?.map (v, target[·])

/-- Iterates over the variables of `target` which do **not** correspond to any in `source`. -/
@[inline, expose] def iterMissedTargets (alignment : VarAlignment source target) :=
  alignment.iterTargetVars.filterMap fun (w, v?) => if v?.isNone then some w else none

/-- Iterates over the variables of `source` which do **not** correspond to any in `target`. -/
@[inline, expose] def iterUnassignedSources (alignment : VarAlignment source target) :=
  alignment.iterSourceVars.filterMap fun (w, v?) => if v?.isNone then some w else none

/-- Whether the variables which correspond to one another are in the same order in `source` as in
`target`. -/
def isOrdered (alignment : VarAlignment source target) : Bool := Id.run do
  -- The lower bound of the next index.
  let mut next : Nat := 0
  for j? in alignment.targetIdxs do
    let some j := j? | continue
    unless next ≤ j do
      return false
    -- Note that we demand a strict monotonic increase.
    next := j.val + 1
  return true

end VarAlignment

/-- Aligns each variable of `source` in turn with the first one in `target` which it can correspond
to, preferring those which come after all that are already aligned, so as to keep to the order of
`target` where possible. -/
def alignVars (source target : Array Var) : VarAlignment source target := Id.run do
  let mut targetIdxs := Vector.replicate source.size none
  let mut sourceIdxs := Vector.replicate target.size none
  -- The index after all of those already aligned.
  let mut next : Nat := 0
  for h : i in 0...source.size do
    let mut found? : Option (Fin target.size) := none
    for h : j in 0...target.size do
      unless sourceIdxs[j].isNone && target[j].updateEq source[i] do continue
      if next ≤ j then
        found? := some ⟨j, by get_elem_tactic⟩
        break
      found? := found? <|> some ⟨j, by get_elem_tactic⟩
    if let some j := found? then
      targetIdxs := targetIdxs.set i (some j)
      sourceIdxs := sourceIdxs.set j (some ⟨i, by get_elem_tactic⟩)
      next := max next (j + 1)
  return { targetIdxs, sourceIdxs }

end ScopeCapsule

/-- An atomic change that can be made to the scope. Note that this might be "smaller" than what a
single command can do. -/
inductive ScopeChange where
  | declareUniverse (name : Name)
  /-- This also activates the scopes which `open` does. -/
  | open (decl : OpenDecl)
  /-- E.g. as due to `open scoped`. -/
  | activate (scope : Name)
  | setOption (name : Name) (value : DataValue)
  /-- Note: `var` is neither included nor omitted. -/
  | declareVariable (var : ScopeCapsule.Var)
  /-- Update the inclusion/omission status of a variable, or its binder plicity. (`var` is recorded
  with no inclusion/omission status.)-/
  | changeVariable (var : ScopeCapsule.Var) (change : ScopeCapsule.VarChange)
deriving BEq, Inhabited

/-- An atomic change to the scope stack, other than ending scopes (for that, see
`StackCapsule.toEnds`). -/
inductive StackChange where
  | enter (header : ScopeHeader)
  | modify (change : ScopeChange)
deriving BEq, Inhabited

namespace ScopeCapsule

/-- The changes to variables from `source` to `target`, in an order in which commands can make them.
Commands refer to variables by name. So a variable is changed before it is shadowed, but
otherwise all are declared first, so that they can be included together.

Variables which are only in `source` are ignored, as no command removes them. -/
def VarAlignment.toScopeChanges {source target : Array Var}
    (alignment : VarAlignment source target) : Array ScopeChange := Id.run do
  let toScopeChange : Var × VarChange → ScopeChange
    | (v, change) => .changeVariable v.withoutIncludeOmit change
  let mut changes := #[]
  -- What is still to be included or omitted.
  let mut later : Array (Var × VarChange) := #[]
  for (v, w) in alignment.iterAligned do
    let (binders, statuses) := v.changesTo w |>.partition (· matches .binderUpdate _)
    changes := changes ++ binders.map fun change => toScopeChange (v, change)
    later := later ++ statuses.map (v, ·)
  for v in alignment.iterMissedTargets do
    let (shadowed, rest) := later.partition (·.1.hasSameId v)
    changes := changes ++ shadowed.map toScopeChange |>.push (.declareVariable v.withoutIncludeOmit)
    later := rest ++ (v.withoutIncludeOmit.changesTo v).map (v, ·)
  return changes ++ later.map toScopeChange

-- The changes from `source` to `target` which commands can make in a scope, in the order in which
-- to make them: a variable can depend on all the rest, and Lean elaborates variables again at each
-- later command. What only `source` has is ignored, as no command removes it, and so are the
-- namespace and section modifiers, which only entering a scope changes. `alignment` says which
-- variables correspond.
def changesTo (source target : ScopeCapsule)
    (alignment : VarAlignment source.vars target.vars := alignVars source.vars target.vars) :
    Array ScopeChange := Id.run do
  let mut changes := #[]
  -- The oldest first, for these and the open declarations.
  for u in target.levelNames.reverse do
    unless source.levelNames.contains u do changes := changes.push (.declareUniverse u)
  let mut opened : NameSet := {}
  for d in target.openDecls.reverse.eraseDups do
    if source.openDecls.contains d then continue
    changes := changes.push (.open d)
    if let .simple ns _ := d then opened := opened.insert ns
  for n in target.activeScopes do
    unless source.activeScopes.contains n || opened.contains n do
      changes := changes.push (.activate n)
  for (k, v) in target.userOpts do
    unless source.userOpts.find? k == some v do changes := changes.push (.setOption k v)
  return changes ++ alignment.toScopeChanges

end ScopeCapsule

-- Whether `later` might be possible only thanks to `earlier`. (For now, we do not ask whether
-- `earlier` might be in the way of `later`; see `Directives.approach`.)
def StackChange.mayInfluence (earlier later : StackChange) : Bool :=
  match earlier, later with
  -- Entering a namespace creates it.
  | .enter (.namespace _), .modify (.open _)
  | .enter (.namespace _), .modify (.activate _) => true
  -- The type of a variable can depend on the names and notation available, on options such as
  -- `autoImplicit`, on universes, and on other variables, but not on which are included.
  | .modify (.changeVariable _ .include), .modify (.declareVariable _)
  | .modify (.changeVariable _ .omit), .modify (.declareVariable _) => false
  | _, .modify (.declareVariable _) => true
  | .modify (.declareVariable _), .modify (.changeVariable ..) => true
  | _, _ => false

end ImportGraph.Splice
