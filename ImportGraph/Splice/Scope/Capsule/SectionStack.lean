module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic.Core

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
