/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic

import ImportGraph.Splice.Scope.Capsule.Capture
import ImportGraph.Splice.Scope.Modify

/-!
# `StackCapsule`

> "A stack capsule, which captures a scope capsule per stack element (and its header)."

Each element says how a scope was entered (its header), and what the scope is, in full. So an
element makes sense without the others, and nothing says that a scope extends the one before it:
> "there may be [a] metaprogram we don't know about that can modify scopes."

What it takes to get from one scope to the next is worked out only where commands are written for it
(see `StackCapsule.toSteps`), and what no command can do is reported there.

A stack capsule need not start at the root scope: it is a segment of the scope stack, entered from
some other scope.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

-- How a scope is entered.
inductive ScopeHeader where
  -- `namespace part`, where `part` is not anonymous, but may have several components.
  | namespace (part : Name)
  -- `modifiers` are those which the section adds to the scope it is entered from.
  | section (name? : Option Name) (modifiers : ScopeCapsule.Section)
deriving BEq, Inhabited, Repr

-- The scope in effect after `namespace part` in `scope`.
def ScopeCapsule.enterNamespace (scope : ScopeCapsule) (part : Name) : ScopeCapsule :=
  part.components.foldl (init := scope) fun scope component =>
    let currNamespace := scope.currNamespace ++ component
    { scope with currNamespace, activeScopes := scope.activeScopes.insert currNamespace }

structure StackCapsule.Element where
  header : ScopeHeader
  -- All of the scope, including the modifiers in `header`.
  scope : ScopeCapsule
deriving BEq

structure StackCapsule where
  -- Outermost first.
  elements : List StackCapsule.Element := []
deriving BEq, Inhabited

/-
> "I'm not sure if scope capsules in the stack capsule should be 1-to-1 with scopes in the actual
> lean scope stack, or if we can already coalesce"

They can be coalesced when capturing, if no information is lost: that is, if the scope left out is
just what `namespace` makes of the scope outside of it. This does not hide an ancestor we might
want to stop at either, as `captureStackUntil` looks at each scope before it is added here.
-/
-- `stack` with `outer` around it, where `outer` was entered from the scope `parent`. If it was
-- entered by `namespace A` and nothing was done before `namespace B`, they become `namespace A.B`.
def StackCapsule.pushOuter (stack : StackCapsule) (outer : StackCapsule.Element)
    (parent : ScopeCapsule) : StackCapsule :=
  match outer.header, stack.elements with
  | .namespace part, { header := .namespace part', scope } :: rest =>
    if outer.scope == parent.enterNamespace part then
      { elements := { header := .namespace (part ++ part'), scope } :: rest }
    else { elements := outer :: stack.elements }
  | _, elements => { elements := outer :: elements }

/-
> "Capturing a stack capsule iteratively. In our case, until some condition is met about the current
> scope that makes it a tolerable ancestor for our targeted scope capsule."
-/
-- The innermost scopes, up to the first for which `stop` holds, and that scope. If there is none,
-- this is the root scope, which cannot be ended. (`stop` is also given the root scope, to compare.)
def captureStackUntil (stop : (scope root : ScopeCapsule) → Bool) :
    CommandElabM (StackCapsule × ScopeCapsule) := do
  let scopes := (← getScopes).zipWith (ys := (← getEnv).activeScopesStack) fun scope activeScopes =>
    (scope.header, scope.capture activeScopes)
  return go ((scopes.getLast?.map (·.2)).getD {}) {} scopes
where
  go (root : ScopeCapsule) (stack : StackCapsule) :
      List (String × ScopeCapsule) → StackCapsule × ScopeCapsule
    | [] => (stack, {})
    | [_] => (stack, root)
    | (header, scope) :: outer@(_, parent) :: rest =>
      if stop scope root then (stack, scope) else
        -- Only `namespace` changes the namespace.
        let header : ScopeHeader := if scope.currNamespace == parent.currNamespace then
            .section (if header.isEmpty then none else some (.mkSimple header))
              (scope.toSection \ parent.toSection)
          else .namespace (.mkSimple header)
        go root (stack.pushOuter { header, scope } parent) (outer :: rest)

-- The whole scope stack above the root scope, and the root scope.
def captureStack : CommandElabM (StackCapsule × ScopeCapsule) := captureStackUntil fun _ _ => false

/-
> "We also want to turn a stack capsule into a (coalesced) sequence of `end`ings which ends it. This
> should be straightforward and not necessarily require elaboration; we can probably 'trust' this."
-/
-- The commands ending the scopes of `stack`, in the order in which they are to be elaborated.
def StackCapsule.toEnds (stack : StackCapsule) : Array Command := Unhygienic.run do
  -- One `end` ends namespaces which are directly in one another, whatever was done in them.
  let headers : List ScopeHeader := stack.elements.foldr (init := []) fun { header, .. } headers =>
    match header, headers with
    | .namespace part, .namespace part' :: rest => .namespace (part ++ part') :: rest
    | _, _ => header :: headers
  headers.reverse.toArray.mapM fun
    | .namespace name | .section (some name) _ => `(command| end $(mkIdent name))
    | .section none _ => `(command| end)

end ImportGraph.Splice
