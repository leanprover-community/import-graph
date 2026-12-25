/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic

import ImportGraph.Splice.Scope.Capsule.Capture
import ImportGraph.Splice.Scope.ActiveScopes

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

/-
> "I'm not sure if scope capsules in the stack capsule should be 1-to-1 with scopes in the actual
> lean scope stack, or if we can already coalesce a `namespace Foo.Bar.Baz ...` (which will have
> produced multiple scopes) into a single stack capsule element."

They are 1-to-1, so that there is only one way to represent a stack. Commands are coalesced when
they are written: see `CommandComponent.render` and `StackCapsule.toEnds`.
-/
-- How a scope is entered. `namespace A.B` enters two, and so does `section A.B`.
inductive ScopeHeader where
  | namespace (part : String)
  -- `modifiers` are those which the section adds to the scope it is entered from.
  | section (name? : Option String) (modifiers : SectionModifiers)
deriving BEq, Inhabited, Repr

/-- Whether the current scope is a section or not (and is therefore a namespace). Returns `none`
if we are in the base scope (and so the scope is not endable). -/
def currentScopeIsSection? : List Scope → Option Bool
  | [] | [_] => none
  | a :: b :: _ => a.currNamespace == b.currNamespace

-- How the current scope was entered, or `none` if it is the base scope.
def captureScopeHeader? (scopes : List Scope) : Option ScopeHeader := do
  let isSection ← currentScopeIsSection? scopes
  let scope :: parent :: _ := scopes | none
  return if isSection then
    .section (if scope.header.isEmpty then none else some scope.header)
      (scope.captureSectionModifiers \ parent.captureSectionModifiers)
  else .namespace scope.header

-- The scope in effect after entering one with `header` from `scope`.
def ScopeCapsule.enter (scope : ScopeCapsule) (header : ScopeHeader) : ScopeCapsule :=
  match header with
  | .namespace part =>
    let currNamespace := .str scope.currNamespace part
    { scope with currNamespace, activeScopes := scope.activeScopes.insert currNamespace }
  | .section _ modifiers =>
    { scope with toSectionModifiers := scope.toSectionModifiers ∪ modifiers }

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
> "Capturing a stack capsule iteratively. In our case, until some condition is met about the current
> scope that makes it a tolerable ancestor for our targeted scope capsule."
-/
-- The innermost scopes, up to the first for which `stop` holds, and that scope. If there is none,
-- this is the root scope, which cannot be ended. (`stop` is also given the root scope, to compare.)
def captureStackUntil (stop : (scope root : ScopeCapsule) → Bool) :
    CommandElabM (StackCapsule × ScopeCapsule) := do
  let capsules := (← getScopes).zipWith (·.capture ·) (← getEnv).activeScopesStack
  let headers := captureScopeHeaders (← getScopes)
  return go (capsules.getLast?.getD {}) [] (capsules.zip headers)
where
  go (root : ScopeCapsule) (elements : List StackCapsule.Element) :
      List (ScopeCapsule × Option ScopeHeader) → StackCapsule × ScopeCapsule
    | (scope, some header) :: outer =>
      if stop scope root then ({ elements }, scope)
      else go root ({ header, scope } :: elements) outer
    | (scope, none) :: _ => ({ elements }, scope)
    | [] => ({ elements }, {})
  -- The header of each scope.
  captureScopeHeaders : List Scope → List (Option ScopeHeader)
    | [] => []
    | scopes@(_ :: outer) => captureScopeHeader? scopes :: captureScopeHeaders outer

-- The whole scope stack above the root scope, and the root scope.
def captureStack : CommandElabM (StackCapsule × ScopeCapsule) := captureStackUntil fun _ _ => false

/-
> "We also want to turn a stack capsule into a (coalesced) sequence of `end`ings which ends it. This
> should be straightforward and not necessarily require elaboration; we can probably 'trust' this."
-/
-- The commands ending the scopes of `stack`, in the order in which they are to be elaborated.
def StackCapsule.toEnds (stack : StackCapsule) : Array Command := Unhygienic.run do
  -- One `end` ends namespaces which are directly in one another, whatever was done in them.
  let joined := (stack.elements.map (·.header)).splitBy fun
    | .namespace _, .namespace _ => true
    | _, _ => false
  joined.reverse.toArray.mapM fun headers => do
    let parts := headers.filterMap fun
      | .namespace part => some part
      | .section name? _ => name?
    if parts.isEmpty then `(command| end) else
      `(command| end $(mkIdent (parts.foldl .str .anonymous)))

end ImportGraph.Splice
