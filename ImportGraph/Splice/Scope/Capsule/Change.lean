/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Stack

/-!
# Changes to scopes

> "This delta indeed ought to be a slightly different type (c.f. `VarChange`)."

A `ScopeChange` is one thing which a command can do to the scope it is in. `ScopeCapsule.changesTo`
lists the changes from one scope to another. It is used in two ways:

* from the scope reached so far to the one targeted, it is what is left to do;
* from the scope before a command to the one after it, it is what the command did.

A `StackChange` also covers entering a scope.
-/

public section

open Lean

namespace ImportGraph.Splice

open ImportGraph.Splice

namespace ScopeCapsule

-- How the variables in scope correspond to those targeted. Two variables can correspond only if
-- they are alike (see `Var.isLike`), and each to at most one.
structure VarAlignment where
  -- The variables in scope, each with the one targeted, if any.
  inScope : Array (Var × Option Var) := #[]
  -- Whether those in scope which are targeted are in the order targeted.
  isOrdered := true
  -- Variables targeted which are not in scope, but should come before one which is.
  skipped : Array Var := #[]
  -- Variables targeted which are not in scope, and come after all of those which are.
  new : Array Var := #[]

def alignVars (reached target : Array Var) : VarAlignment := Id.run do
  let mut alignment : VarAlignment := {}
  let mut remaining := target
  for v in reached do
    if let some i := remaining.findIdx? (·.isLike v) then
      alignment := { alignment with
        inScope := alignment.inScope.push (v, remaining[i]!)
        skipped := alignment.skipped ++ remaining.take i }
      remaining := remaining.drop (i + 1)
    -- One which was skipped may be in scope after all, but later.
    else if let some i := alignment.skipped.findIdx? (·.isLike v) then
      alignment := { alignment with
        inScope := alignment.inScope.push (v, alignment.skipped[i]!)
        isOrdered := false
        skipped := alignment.skipped.eraseIdx! i }
    else alignment := { alignment with inScope := alignment.inScope.push (v, none) }
  return { alignment with new := remaining }

end ScopeCapsule

-- One thing which a command can do to the scope it is in.
inductive ScopeChange where
  | declareUniverse (name : Name)
  -- This also activates the scopes which `open` does.
  | open (decl : OpenDecl)
  -- As by `open scoped`.
  | activate (scope : Name)
  | setOption (name : Name) (value : DataValue)
  -- `var` is neither included nor omitted, which takes another change.
  | declareVariable (var : ScopeCapsule.Var)
  -- `var` is the variable as it is to be for `.binder`, and as it is for the others. It does not
  -- say whether it is included or omitted.
  | changeVariable (var : ScopeCapsule.Var) (change : ScopeCapsule.VarChange)
deriving BEq, Inhabited

-- One thing which a command can do to the scope stack, other than ending scopes (for that, see
-- `StackCapsule.toEnds`).
inductive StackChange where
  | enter (header : ScopeHeader) (modifiers : ScopeCapsule.Section)
  | inScope (change : ScopeChange)
deriving BEq, Inhabited

namespace ScopeCapsule

-- The changes from `v` to `w`, which is like it.
private def Var.changesTo (v w : Var) : Array ScopeChange :=
  (if v.binderInfo == w.binderInfo then #[] else #[.changeVariable w.withoutStatus .binder])
    ++ (if w.isIncluded && !v.isIncluded then #[.changeVariable v.withoutStatus .included] else #[])
    ++ (if w.isOmitted && !v.isOmitted then #[.changeVariable v.withoutStatus .omitted] else #[])

-- The changes to variables from `reached` to `target`, in an order in which commands can make them.
-- Commands refer to variables by name. So a variable is changed before it is shadowed, but
-- otherwise all are declared first, so that they can be included together.
private def varChanges (reached target : Array Var) : Array ScopeChange := Id.run do
  let alignment := alignVars reached target
  let (binders, statuses) := alignment.inScope.flatMap (fun
    | (v, some w) => v.changesTo w
    | (_, none) => #[]) |>.partition (· matches .changeVariable _ .binder)
  let mut changes := binders
  let mut later := statuses
  for v in alignment.skipped ++ alignment.new do
    let (shadowed, rest) := later.partition fun
      | .changeVariable w _ => w.name?.isSome && w.name? == v.name?
      | _ => false
    changes := changes ++ shadowed |>.push (.declareVariable v.withoutStatus)
    later := rest ++ v.withoutStatus.changesTo v
  return changes ++ later

-- The changes from `reached` to `target` which commands can make in a scope, in the order in which
-- to make them: a variable can depend on all the rest, and Lean elaborates variables again at each
-- later command. What only `reached` has is ignored, as no command removes it, and so are the
-- namespace and section modifiers, which only entering a scope changes.
def changesTo (reached target : ScopeCapsule) : Array ScopeChange := Id.run do
  let mut changes := #[]
  -- The oldest first, for these and the open declarations.
  for u in target.levelNames.reverse do
    unless reached.levelNames.contains u do changes := changes.push (.declareUniverse u)
  let mut opened : NameSet := {}
  for d in target.openDecls.reverse.eraseDups do
    if reached.openDecls.contains d then continue
    changes := changes.push (.open d)
    if let .simple ns _ := d then opened := opened.insert ns
  for n in target.activeScopes do
    unless reached.activeScopes.contains n || opened.contains n do
      changes := changes.push (.activate n)
  for (k, v) in target.userOpts do
    unless reached.userOpts.find? k == some v do changes := changes.push (.setOption k v)
  return changes ++ varChanges reached.vars target.vars

end ScopeCapsule

/-
> "We can be rather discriminating with this: most things won't influence anything else, and
> sometimes whether something might influence something else can be determined from not only the
> nature of the command (e.g. `open`) but the diff it caused to the scope capsule."
-/
-- Whether `later` might be possible only thanks to `earlier`. (For now, we do not ask whether
-- `earlier` might be in the way of `later`; see `Steps.approach`.)
def StackChange.mayInfluence (earlier : StackChange) (later : ScopeChange) : Bool :=
  match earlier, later with
  -- Entering a namespace creates it.
  | .enter (.namespace _) _, .open _ | .enter (.namespace _) _, .activate _ => true
  -- The type of a variable can depend on the names and notation available, on options such as
  -- `autoImplicit`, on universes, and on other variables, but not on which are included.
  | .inScope (.changeVariable _ .included), .declareVariable _
  | .inScope (.changeVariable _ .omitted), .declareVariable _ => false
  | _, .declareVariable _ => true
  | .inScope (.declareVariable _), .changeVariable .. => true
  | _, _ => false

end ImportGraph.Splice
