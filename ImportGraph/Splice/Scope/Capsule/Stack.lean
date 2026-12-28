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

A convenient semantic representation of part of a stack, using `ScopeCapsule`s to represent scopes.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

/-- How a scope can be entered (atomically). Note that e.g. `namespace A.B` enters two scopes, and therefore is represented by two `ScopeHeader`s. -/
inductive ScopeHeader where
  | namespace (part : String)
  /-- An entrance into a `section`. `name? := none` if anonymous. Note that `newModifiers` is only
  the modifiers added by the new section, and should not include preexisting modifiers. -/
  | section (name? : Option String) (newModifiers : SectionModifiers)
deriving BEq, Inhabited, Repr

/-- Whether the current scope is a section or not (and is therefore a namespace). Returns `none`
if we are in the base scope (and so the scope is not endable). -/
def currentScopeIsSection? : List Scope → Option Bool
  | [] | [_] => none
  | a :: b :: _ => a.currNamespace == b.currNamespace

/-- How the current scope was entered (section or namespace), or `none` if it is the base scope. -/
def captureScopeHeader? (scopes : List Scope) : Option ScopeHeader := do
  let isSection ← currentScopeIsSection? scopes
  let scope :: parent :: _ := scopes | none
  if isSection then
    some <| .section (if scope.header.isEmpty then none else some scope.header)
      (scope.captureSectionModifiers \ parent.captureSectionModifiers)
  else
    some <| .namespace scope.header

/-- The scope in effect after entering a new scope via `header`, starting from `scope`. -/
def ScopeCapsule.enter (scope : ScopeCapsule) (header : ScopeHeader) : ScopeCapsule :=
  match header with
  | .namespace part =>
    let currNamespace := .str scope.currNamespace part
    { scope with currNamespace, activeScopes := scope.activeScopes.insert currNamespace }
  | .section _ newModifiers =>
    { scope with toSectionModifiers := scope.toSectionModifiers ∪ newModifiers }

/-- An element of a `StackCapsule`, representing an entrance into a scope and the scope capsule. -/
structure StackCapsule.Element where
  /-- How the scope that this element represents was entered. -/
  header : ScopeHeader
  /-- The entire scope constructed underneath `header`. This should be compatible with `header` in
  the sense that if `header` is a `.namespace`, the last component of the `currNamespace` is the
  same as given in `header`, and if `header` is a `section`, the `newModifiers` are included in
  these modifiers (unless some unusual metaprograms are at work). -/
  scope : ScopeCapsule
deriving Inhabited, BEq

/--
A convenient semantic representation of some stretch of a scope stack, using `ScopeCapsule`s. Like a list of `Scope`s, a `StackCapsule` records the full scope capsule at each entered scope.

Note that it never contains the root scope. This makes every `StackCapsule` endable, and forces the root scope to be handled on its own. (One cannot undo certain modifications to the root scope, so it is helpful to split out nonuniform behavior.)
-/
structure StackCapsule where
  /-- Outermost (closes to the root) first. Reversed direction with respect to the scope stack. -/
  elements : List StackCapsule.Element := []
deriving BEq, Inhabited

/--
Captures a stack capsule iteratively from the current (innermost) scope outwards until some
condition is met for the examined scope. Returns the `scope : ScopeCapsule` for which
`stop scope root` was true separately (and does not include it in the `StackCapsule`.) If `stop` is
never true, this is the root scope. (Note that we do not distinguish between the case where
`stop root root` is true and the case where it is false.)
-/
def captureStackUntil (stop : (scope root : ScopeCapsule) → Bool) :
    CommandElabM (StackCapsule × ScopeCapsule) := do
  let scopes ← getScopes
  let activeScopesStack := (← getEnv).activeScopesStack
  let root := match scopes.getLast?, activeScopesStack.getLast? with
    | some root, some activeScopes => root.capture activeScopes
    | _, _ => {}
  let mut elements := []
  let mut remaining := scopes
  for scope in scopes, activeScopes in activeScopesStack do
    let capsule := scope.capture activeScopes
    -- Only the root scope has a header of `none`.
    let some header := captureScopeHeader? remaining | return ({ elements }, capsule)
    if stop capsule root then return ({ elements }, capsule)
    elements := { header, scope := capsule } :: elements
    remaining := remaining.tail
  return ({ elements }, root)

/-- The whole scope stack above the current stack and the root scope. -/
@[inline]
def captureStack : CommandElabM (StackCapsule × ScopeCapsule) := captureStackUntil fun _ _ => false

/-- The `end` commands which end the scopes of `stack`, in the order in which they would need to be
elaborated to end them. -/
def StackCapsule.toEnds (stack : StackCapsule) [Monad m] [MonadQuotation m]
    : m (Array Command) := do
  let joined := (stack.elements.map (·.header)).splitBy fun
    | .namespace _, .namespace _
    | .section (some _) .., .section (some _) .. => true
    | _, _ => false
  joined.toArray.reverse.mapM fun headers => do
    let parts := headers.filterMap fun
      | .namespace part => some part
      | .section name? _ => name?
    if parts.isEmpty then `(command| end) else
      `(command| end $(← mkIdentFromRef (parts.foldl .str .anonymous)))

end ImportGraph.Splice
