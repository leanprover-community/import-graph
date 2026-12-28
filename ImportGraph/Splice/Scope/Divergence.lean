/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Change

import ImportGraph.Lean.List
import ImportGraph.Lean.Scope
import ImportGraph.Splice.Scope.Capsule.Capture
import ImportGraph.Splice.Scope.Capsule.Syntax

/-!
# Divergences

A `Divergence` is how one scope differs from another, targeted one: what only one of them has, as
`StackChange`s, and what is there in both, but does not match. What is extra is split by whether our
own commands added it. For what can go wrong on the way there, see:

* `SpecificationError`: the scope specification does not make sense, whatever scope we are in.
* `Directives.Failure`: no command makes a change we want.
* `FailedEnd`: a scope cannot be ended.

All of these stay data until they are reported: see `ImportGraph.Splice.Scope.Messages`. Whenever
the scope we get is not the one we want, the `Divergence` should say so. The only exceptions are the
order in which namespaces are opened, and how often each is.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

/-- A way in which two scopes differ which takes both of them to state, as opposed to a change which
only one of them has. -/
inductive Mismatch where
  /-- Namespaces are compared as a whole, and not as parts to enter. -/
  | namespaceDiffers (reached target : Name)
  /-- These universes are in another order. (The newest is first, as in
  `ScopeCapsule.levelNames`.) -/
  | universeOrder (reached target : List Name)
  /-- These variables, which both scopes have, are in another order. Both arrays have the same
  variables, as they are in the scope we reached. -/
  | variableOrder (reached target : Array ScopeCapsule.Var)
  /-- The name of `var` refers to `other`, which is not targeted, but was declared later. -/
  | variableShadowed (var other : ScopeCapsule.Var)

/-- How the scope we reached differs from the one targeted. Section modifiers are given as entering
a `section` with them, since that is what it takes to get them. (For namespaces, see
`Mismatch.namespaceDiffers`.) -/
structure Divergence where
  /-- What only the target has. -/
  missing : Array StackChange := #[]
  /-- What only the scope we reached has, though none of our own commands added it: it was there
  already. -/
  inherited : Array StackChange := #[]
  /-- What only the scope we reached has, and which one of our own commands added. -/
  added : Array StackChange := #[]
  mismatches : Array Mismatch := #[]

-- Whether `r'` and `t'` only differ as `r` and `t` do, since the same is added at the end of both.
private def isExtensionOf {α} [BEq α] (r' t' r t : List α) : Bool :=
  r.isPrefixOf r' && t.isPrefixOf t' && r'.drop r.length == t'.drop t.length

/-- Whether there is no need to report `inner`, as `outer` is already reported for the same scope or
for one outside of it. -/
def Mismatch.covers (outer inner : Mismatch) : Bool :=
  match outer, inner with
  | .namespaceDiffers r t, .namespaceDiffers r' t' =>
    isExtensionOf r'.components t'.components r.components t.components
  | .universeOrder r t, .universeOrder r' t' =>
    isExtensionOf r'.reverse t'.reverse r.reverse t.reverse
  | .variableOrder r t, .variableOrder r' t' => isExtensionOf r'.toList t'.toList r.toList t.toList
  | .variableShadowed v w, .variableShadowed v' w' => v == v' && w == w'
  | _, _ => false

/-- What is left of `inner` besides `outer`, which is about the same scope or one outside of it:
what differs in a scope also does in those entered from it. -/
def Divergence.minus (inner outer : Divergence) : Divergence where
  missing := inner.missing.filter (!outer.missing.contains ·)
  inherited := inner.inherited.filter (!outer.inherited.contains ·)
  added := inner.added.filter (!outer.added.contains ·)
  mismatches := inner.mismatches.filter fun m => !outer.mismatches.any (·.covers m)

instance : SDiff Divergence := ⟨(·.minus)⟩

/-! ## Tolerance -/

/-- A choice of kinds of changes. -/
structure ChangeKinds where
  modifiers := false
  universes := false
  /-- This includes `open scoped`. -/
  opens := false
  options := false
  variables := false
deriving Inhabited, Repr

def ChangeKinds.contains (kinds : ChangeKinds) : StackChange → Bool
  | .enter (.section ..) => kinds.modifiers
  | .enter (.namespace _) => false
  | .modify change => match change with
    | .declareUniverse _ => kinds.universes
    | .open _ | .activate _ => kinds.opens
    | .setOption .. => kinds.options
    | .declareVariable _ => kinds.variables
    -- Variables which are included are never tolerated, as they are in every theorem.
    | .changeVariable .. => false

/-- Which divergences are acceptable. -/
structure Tolerance where
  /-- What may be there already in an ancestor of the scope we want: this is often harmless, while
  ending scopes to be rid of it changes more of the source. -/
  inherited : ChangeKinds := {}
  /-- What our own commands may add. For `opens`, we also write them such that they do, if they read
  better then: `open Set Finset` also opens `Set.Finset`. -/
  added : ChangeKinds := {}
  /-- This matters only where universes are given explicitly, as in `foo.{0, 1}`. -/
  universeOrder := false
deriving Inhabited, Repr

def Tolerance.exact : Tolerance := {}

/-- The namespace and section modifiers must be right, but there can be more of the rest. Our own
commands may only open more. -/
def Tolerance.default : Tolerance where
  inherited := { universes := true, opens := true, options := true, variables := true }
  added := { opens := true }
  universeOrder := true

def Tolerance.allowsMismatch (t : Tolerance) : Mismatch → Bool
  | .universeOrder .. => t.universeOrder
  | .namespaceDiffers .. | .variableOrder .. | .variableShadowed .. => false

def Tolerance.allows (t : Tolerance) (divergence : Divergence) : Bool :=
  divergence.missing.isEmpty && divergence.inherited.all t.inherited.contains &&
    divergence.added.all t.added.contains && divergence.mismatches.all t.allowsMismatch

/-! ## Comparing scopes -/

-- Whether what `change` changes is there: a variable must be declared before it can be changed.
def ScopeCapsule.isReadyFor (scope : ScopeCapsule) : ScopeChange → Bool
  | .changeVariable v _ => scope.vars.any (·.updateEq v)
  | _ => true

-- The variables whose names, as `target` uses them, refer to variables which are not targeted
-- instead, each with the latter.
private def ScopeCapsule.VarAlignment.shadowedVars {reached target : Array Var}
    (alignment : VarAlignment reached target) : Array (Var × Var) := Id.run do
  let mut shadowed := #[]
  for j? in alignment.targetIdxs do
    let some j := j? | continue
    let v := target[j]
    -- If `target` shadows it too, then its name should not refer to it.
    if target.any (start := j + 1) (·.hasSameId v) then continue
    -- Its name refers to the last variable which has it.
    let last? := alignment.iterSourceVars.fold (init := none) fun last? found =>
      if found.1.hasSameId v then some found else last?
    -- If that is another variable which is targeted, then they are just not in order.
    if let some (other, none) := last? then
      shadowed := shadowed.push (v, other)
  return shadowed

/-- How `reached` differs from `target`, where `effects` are the changes which our own commands made
on the way to `reached`. -/
def ScopeCapsule.divergenceFrom (reached target : ScopeCapsule)
    (effects : Array StackChange := #[]) : Divergence := Id.run do
  let modifiers (s : SectionModifiers) : Array StackChange :=
    if s.isModified then #[.enter (.section none s)] else #[]
  let alignment := alignVars reached.vars target.vars
  -- If a variable is not declared, that says enough.
  let missing := (reached.changesTo target alignment).filter reached.isReadyFor
    |>.map StackChange.modify
  let extra := (target.changesTo reached alignment.symm).filter fun
    -- The other binder, or value, is missing.
    | .changeVariable _ (.binderUpdate _) => false
    | .setOption k _ => (target.userOpts.find? k).isNone
    -- This is due to the namespace, and so if it is not wanted, `namespaceDiffers` says so.
    | .activate ns => !ns.isPrefixOf reached.currNamespace
    | _ => true
  let (added, inherited) := (modifiers (reached.toSectionModifiers \ target.toSectionModifiers)
    ++ extra.map StackChange.modify).partition effects.contains
  let mut mismatches : Array Mismatch := #[]
  unless reached.currNamespace == target.currNamespace do
    mismatches := mismatches.push (.namespaceDiffers reached.currNamespace target.currNamespace)
  let both := reached.levelNames.inter target.levelNames
  let both' := target.levelNames.inter reached.levelNames
  unless both == both' do mismatches := mismatches.push (.universeOrder both both')
  unless alignment.isOrdered do
    mismatches := mismatches.push <| .variableOrder
      (alignment.iterAligned.map (·.1)).toArray (alignment.symm.iterAligned.map (·.2)).toArray
  for (v, other) in alignment.shadowedVars do
    mismatches := mismatches.push (.variableShadowed v other)
  return {
    missing := modifiers (target.toSectionModifiers \ reached.toSectionModifiers) ++ missing
    inherited, added, mismatches }

/-- How each scope of `reached` differs from the same one of `target`, leaving out what already is
so in a scope outside of it. For `effects`, see `ScopeCapsule.divergenceFrom`. -/
def StackCapsule.divergencesFrom (reached target : StackCapsule) (effects : Array StackChange) :
    Array (StackCapsule.Element × Divergence) := Id.run do
  let mut found := #[]
  for (r, t) in reached.elements.zip target.elements do
    let divergence := r.scope.divergenceFrom t.scope effects
    found := found.push (t, found.foldl (· \ ·.2) divergence)
  return found

/-! ## Messages -/

def ScopeCapsule.Var.toMessageData (v : ScopeCapsule.Var) : MessageData :=
  -- `Unhygienic` is fine here since we don't need macro scopes.
  match Unhygienic.run (ScopeCapsule.Var.toVariableSyntax? #[v]) with
  | some stx => m!"{stx}"
  -- The above should always return `some _`.
  | none => m!"<variable {v.srcDecl}>"

instance : ToMessageData ScopeChange where
  toMessageData
    | .declareUniverse u => m!"universe {u}"
    | .open d => m!"open {d}"
    | .activate ns => m!"open scoped {ns}"
    | .setOption k v => m!"set_option {k} {v}"
    | .declareVariable v => v.toMessageData
    | .changeVariable v update@(.binderUpdate _) => (v.update update).toMessageData
    | .changeVariable v .include => m!"include {v.narrowRef}"
    | .changeVariable v .omit => m!"omit {v.narrowRef}"

def SectionModifiers.toMessageData (s : SectionModifiers) : MessageData :=
  match Unhygienic.run s.toSyntax? with
  | some stx => m!"{stx} section"
  | none => m!"section"

def ScopeHeader.toMessageData : ScopeHeader → MessageData
  | .namespace part => m!"namespace {part}"
  | .section none modifiers => modifiers.toMessageData
  | .section (some name) modifiers => m!"{modifiers.toMessageData} {name}"

instance : ToMessageData StackChange where
  toMessageData
    | .enter header => header.toMessageData
    | .modify change => m!"{change}"

-- The scope as one would refer to it, with all of its namespace.
def StackCapsule.Element.toMessageData (element : StackCapsule.Element) : MessageData :=
  let ns := element.scope.currNamespace
  match element.header with
  | .namespace _ => m!"`namespace {ns}`"
  | header@(.section ..) =>
    if ns.isAnonymous then m!"`{header.toMessageData}`" else m!"`{header.toMessageData}` in `{ns}`"

/-- Says that `change` is missing. -/
def StackChange.missingToMessageData (change : StackChange) : MessageData :=
  match change with
  | .modify (.changeVariable v (.binderUpdate _)) =>
    m!"[DRAFT] The variable `{v.narrowRef}` is not as in{indentD m!"{change}"}"
  | .modify _ => m!"[DRAFT] The scope does not have{indentD m!"{change}"}"
  | .enter _ => m!"[DRAFT] The scope is not in a `{change}`"

def Mismatch.toMessageData : Mismatch → MessageData
  | .namespaceDiffers reached target => m!"[DRAFT] The namespace is `{reached}`, not `{target}`"
  | .universeOrder reached target =>
    let names (us : List Name) := m!" ".joinSep (us.reverse.map (m!"{·}"))
    m!"[DRAFT] The universes are in the order `{names reached}`, not `{names target}`. This \
      matters only where they are given explicitly."
  | .variableOrder reached target =>
    let vars (vs : Array ScopeCapsule.Var) :=
      indentD (m!"\n".joinSep (vs.toList.map (·.toMessageData)))
    m!"[DRAFT] The variables are in the order{vars reached}\ninstead of{vars target}"
  | .variableShadowed v other =>
    m!"[DRAFT] The name of{indentD v.toMessageData}\nrefers to another variable instead, declared \
      later:{indentD other.toMessageData}"

end ImportGraph.Splice
