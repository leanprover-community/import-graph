module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic

import ImportGraph.Splice.Scope.Capsule.Capture

open Lean Elab Command

public section

namespace ImportGraph.Splice.Scope

/-- A model of a section or namespace sequence in a `Scope` stack.

Note that, unlike the `Scope` stack itself, which produces a `Scope` for each *component* of a
`namespace` or `section` command (e.g. `namespace A.B` pushes two scopes on the stack, one for `A`
and one for `B`), we allow a `SectionStackElement` to represent a contiguous "singly-endable"
sequence of namespaces or sections. E.g., we might represent `namespace A.B` by just
``.namespace `A.B``. -/
inductive SectionStackElement where
  /-- A part of a section. Note that this is *not* the current section, necessarily.
  `part := none` indicates that the section is anonymous. We expect any `n` in `part? := some n`
  to not be `.anonymous`. -/
  /-
  Note: we use `Option Name` instead of `Name` to emphasize the fact that anonymous sections must
  be ended separately, and so should not be collated with adjacent named sections.
  -/
| section (part? : Option Name)
  /-- A part of a namespace. Note that this is *not* the current namespace, necessarily. -/
| namespace (part : Name)
deriving BEq, Inhabited, Repr

/-- Creates the `end ..` command that can end the given stack element. -/
def SectionStackElement.toEndCommand [Monad m] [MonadQuotation m]
    (s : SectionStackElement) (canonical := false) : m (TSyntax ``Parser.Command.end) :=
  match s with
  | .section none => `(Parser.Command.end| end)
  | .section (some n) | .namespace n => do
    `(Parser.Command.end| end $(← mkIdentFromRef n canonical))

/--
Create the (raw) corresponding command. Note that since `SectionStackElement`s only hold
namespace/section parts, this might not produce the correct current namespace if used in isolation.
-/
def SectionStackElement.toCommand [Monad m] [MonadQuotation m]
    (s : SectionStackElement) (canonical := false) : m Command :=
  match s with
  | .section none => `(command| section)
  | .section (some n) => do `(command| section $(← mkIdentFromRef n canonical))
  | .namespace n => do `(command| namespace $(← mkIdentFromRef n canonical))

/-- Whether the current scope is a section or not (and is therefore a namespace). Returns `none`
if we are in the base scope (and so the scope is not endable). -/
def currentScopeIsSection? : List Scope → Option Bool
  | [] | [_] => none
  | a :: b :: _ => a.currNamespace == b.currNamespace

/-- Whether the current scope is an anonymous section or not (and is therefore a namespace).
Returns `none` if we are in the base scope (and so the scope is not endable). -/
def currentScopeIsAnonymousSection? : List Scope → Option Bool
  | [] | [_] => none
  | { header .. } :: _ => header.isEmpty

/-- Just the atomic current scope, not accounting for multicomponent namespaces or sections.
Returns `none` if we are in the base scope. -/
def SectionStackElement.atomicOfScopes? (scopes : List Scope) : Option SectionStackElement := do
  let scope ← scopes.head?
  let isSection ← currentScopeIsSection? scopes
  if scope.header.isEmpty then
    return .section none
  let n := .mkSimple scope.header
  return if isSection then .section (some n) else .namespace n

/-- An array of `SectionStackElement`s with the innermost scope at the end of the `Array` and
scopes closer to the base scope towards the beginning. It should only contain endable scopes. -/
structure SectionStack where stack : Array SectionStackElement := #[]
deriving BEq, Inhabited, Repr
/-- An array of `SectionStackElement`s with the innermost scope at the start of the `Array` and
scopes closer to the base scope towards the end. It should only contain endable scopes. -/
structure RevSectionStack where revStack : Array SectionStackElement := #[]
deriving BEq, Inhabited, Repr

@[inline] def SectionStack.mapOnArray
    (f : Array SectionStackElement → Array SectionStackElement)
    (s : SectionStack) : SectionStack where
  stack := f s.stack
@[inline] def RevSectionStack.mapOnArray
    (f : Array SectionStackElement → Array SectionStackElement)
    (s : RevSectionStack) : RevSectionStack where
  revStack := f s.revStack

nonrec def SectionStack.reverse (s : SectionStack) : RevSectionStack where
  revStack := s.stack.reverse
nonrec def RevSectionStack.reverse (s : RevSectionStack) : SectionStack where
  stack := s.revStack.reverse

/-- Adds the next, inner `SectionStackElement` to the end of the `Array`, collating `.namespace`s
and `.section`s as appropriate. We assume the next element is a scope nested within the scope at
the end of the current `stack`. -/
def SectionStack.pushNext (stack : SectionStack) (s : SectionStackElement) : SectionStack :=
  Id.run do
  let some back := stack.stack.back? | { stack := #[s] }
  match back, s with
  | .section none, s
  | s, .section none
  | .section _, .namespace _
  | .namespace _, .section _ => stack.mapOnArray (·.push s)
  | .section (some n₁), .section (some n₂) => stack.mapOnArray (·.pop.push <| .section (n₁ ++ n₂))
  | .namespace n₁, .namespace n₂ => stack.mapOnArray (·.pop.push <| .namespace (n₁ ++ n₂))

/-- Adds the previous, outer `SectionStackElement` to the end of the `Array`, collating
`.namespace`s and `.section`s as appropriate. We assume the next element is a scope containing the
scope at the end of the current `stack`. -/
def RevSectionStack.pushPrior (stack : RevSectionStack) (s : SectionStackElement)
    : RevSectionStack := Id.run do
  let some back := stack.revStack.back? | { revStack := #[s] }
  match back, s with
  | .section none, s
  | s, .section none
  | .section _, .namespace _
  | .namespace _, .section _ => stack.mapOnArray (·.push s)
  | .section (some n₁), .section (some n₂) => stack.mapOnArray (·.pop.push <| .section (n₂ ++ n₁))
  | .namespace n₁, .namespace n₂ => stack.mapOnArray (·.pop.push <| .namespace (n₂ ++ n₁))

/-- Creates commands for the `SectionStack`. Note that these are in the order they would
need to be elaborated, since the first element of the `SectionStack` is the outermost scope,
and therefore the one that should be entered first. -/
def SectionStack.toCommands (s : SectionStack) [Monad m] [MonadQuotation m]
    : m (Array Command) := s.stack.mapM (·.toCommand)

/-- Creates `end` commands for the `RevSectionStack`. Note that these are in the order they would
need to be elaborated, since the first element of the `RevSectionStack` is the innermost scope,
and therefore the one that should be `end`ed first. -/
def RevSectionStack.toEndCommands (s : RevSectionStack) [Monad m] [MonadQuotation m]
    : m (Array (TSyntax ``Parser.Command.end)) := s.revStack.mapM (·.toEndCommand)

/-- Gets the reversed section stack from a `List Scope`, assuming `List Scope` has the innermost
scopes first (as it does in the command state).

The result includes the `RevSectionStack` of all scopes for which `p` is true, the first scope that violates `p`, and the scopes preceding it.

Note that we never add the base scope to the `RevSectionStack`.
-/
def revSectionStackWhile (p : Scope → Bool) (scopes : List Scope)
    : RevSectionStack × Scope × List Scope := Id.run do
  let mut revStack : RevSectionStack := {}
  let mut scopes := scopes
  while let scope :: rest := scopes do
    unless p scope do
      return (revStack, scope, rest)
    let some el := SectionStackElement.atomicOfScopes? scopes
      | return (revStack, scope, rest) -- once we hit the base scope, return
    revStack := revStack.pushPrior el
    scopes := rest
  -- We should have already returned by now due to `atomicOfScopes?`, unless the original `scopes`
  -- was empty (which should not happen, as there is always a base scope).
  return (revStack, { header := "" }, [])

/-- Given a target namespace `ns`, produce `(endCmds, nsCmd?)` where `endCmds` is the requisite
array of `end` commands that must be elaborated in order to allow us to enter the namespace `ns`,
and `nsCmd?` is the `namespace` command that attaches the (necessary) suffix of `ns` to enter the
namespace `ns`. Note that if we are already in the target namespace we return `(#[], none)`. -/
def endAndEnterNsCmds (ns : Name) (scopes : List Scope) [Monad m] [MonadQuotation m]
    : m (Array (TSyntax ``Parser.Command.end) × Option Command) := do
  -- End scopes until the current namespace is a prefix of `ns`.
  let (revStack, scope, _) := revSectionStackWhile (!·.currNamespace.isPrefixOf ns) scopes
  let nsSuffix := ns \ scope.currNamespace -- suffix of `ns` after shared prefix
  let nsCmd? ← if nsSuffix.isAnonymous then pure none else
    SectionStackElement.namespace nsSuffix |>.toCommand
  return (← revStack.toEndCommands, nsCmd?)

-- The innermost `n` endable scopes of `scopes`, as a `RevSectionStack`.
def revSectionStackTake (n : Nat) (scopes : List Scope) : RevSectionStack := Id.run do
  let mut revStack : RevSectionStack := {}
  let mut scopes := scopes
  for _ in 0...n do
    let some el := SectionStackElement.atomicOfScopes? scopes | break
    revStack := revStack.pushPrior el
    scopes := scopes.drop 1
  return revStack

-- How a scope was entered: by `namespace`, or by `section` with the given name (if any). The
-- namespace part entered is recorded in the increment's difference (see `ScopeIncrement`), not
-- here.
inductive ScopeIncrement.Kind where
  | namespace
  | section (name? : Option Name)
deriving BEq, Inhabited, Repr

-- One step up a scope stack: how a scope was entered, and what it added to the scope it was entered
-- from (see `ScopeCapsule.sdiff`), which includes the namespace part it entered and its section
-- modifiers. A `namespace` increment's `diff.currNamespace` is the (non-anonymous) namespace part
-- it entered, and a `section` increment's is anonymous; `captureIncrements` establishes this.
structure ScopeIncrement where
  kind : ScopeIncrement.Kind
  diff : ScopeCapsule

-- The number of `Scope`s the increment stands for (e.g. two for `namespace A.B`).
def ScopeIncrement.numScopes (incr : ScopeIncrement) : Nat :=
  match incr.kind with
  | .namespace => incr.diff.currNamespace.getNumParts
  | .section none => 1
  | .section (some n) => n.getNumParts

-- The innermost `n` endable scopes of `scopes` as increments, outermost first. `activeScopesStack`
-- holds the active scopes of each scope, aligned with `scopes` (see
-- `Environment.activeScopesStack`). Adjacent namespaces are merged when the outer one adds nothing
-- beyond entering it, as when they were entered by a single `namespace A.B`.
open ImportGraph.Splice in
def captureIncrements (n : Nat) (scopes : List Scope) (activeScopesStack : List NameSet) :
    Array ScopeIncrement := Id.run do
  let mut capsules := List.zipWith (fun s a => s.capture a) scopes activeScopesStack
  let mut scopes := scopes
  -- Innermost first, with whether the increment adds nothing beyond entering a namespace.
  let mut incrs : Array (ScopeIncrement × Bool) := #[]
  for _ in 0...n do
    let some isSection := currentScopeIsSection? scopes | break
    let scope :: _ := scopes | break
    let child :: parent :: _ := capsules | break
    let diff := child \ parent
    -- A section does not change the namespace, and a namespace changes it by one component.
    let kind : ScopeIncrement.Kind := if isSection then
      .section (if scope.header.isEmpty then none else some (.mkSimple scope.header))
    else .namespace
    let onlyEntered := kind matches .namespace && diff.levelNames.isEmpty
      && diff.openDecls.isEmpty && diff.toSection.isUnmodified && diff.userOpts == {}
      && diff.vars.isEmpty && diff.activeScopes.toList.all (· == child.currNamespace)
    incrs := incrs.push ({ kind, diff }, onlyEntered)
    scopes := scopes.drop 1
    capsules := capsules.drop 1
  let mut merged : Array (ScopeIncrement × Bool) := #[]
  for (incr, onlyEntered) in incrs.reverse do
    if let some ({ kind := .namespace, diff }, true) := merged.back? then
      if incr.kind matches .namespace then
        merged := merged.pop.push ({ incr with diff := diff.extend incr.diff }, onlyEntered)
        continue
    merged := merged.push (incr, onlyEntered)
  return merged.map (·.1)

