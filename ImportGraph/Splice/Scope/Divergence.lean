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

A `Divergence` is a way in which one scope differs from another, targeted one. This is a plain
comparison, which does not say how it came about. For what can go wrong on the way there, see:

* `SpecificationError`: the scope specification does not make sense, whatever scope we are in.
* `Directive.effect`: a command can do more than it is for.
* `Directives.Failure`: a command does not do what it is for, or there is none.
* `FailedEnd`: a scope cannot be ended.

All of these stay data until they are reported: see `ImportGraph.Splice.Scope.Messages`. Whenever
the scope we get is not the one we want, there should be a `Divergence`. The only exceptions are the
order in which namespaces are opened, and how often each is.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

inductive Divergence where
  -- Only the target is as if this change had been made.
  | missing (change : ScopeChange)
  -- Only the scope we compare to the target is.
  | extra (change : ScopeChange)
  | missingModifiers (modifiers : SectionModifiers)
  | extraModifiers (modifiers : SectionModifiers)
  | namespaceDiffers (reached target : Name)
  -- These universes are in another order. (The newest is first, as in `ScopeCapsule.levelNames`.)
  | universeOrder (reached target : List Name)
  -- The variables are in another order.
  | variableOrder (reached target : Array ScopeCapsule.Var)
  -- The name of `var` refers to `other`, which is not targeted, but was declared later.
  | variableShadowed (var other : ScopeCapsule.Var)

-- Whether `r'` and `t'` only differ as `r` and `t` do, since the same is added at the end of both.
private def isExtensionOf {α} [BEq α] (r' t' r t : List α) : Bool :=
  r.isPrefixOf r' && t.isPrefixOf t' && r'.drop r.length == t'.drop t.length

-- Whether there is no need to report `inner`, as `outer` is already reported for the same scope or
-- for one outside of it: what differs in a scope also does in those entered from it.
def Divergence.covers (outer inner : Divergence) : Bool :=
  match outer, inner with
  | .missing c, .missing c' | .extra c, .extra c' => c == c'
  | .missingModifiers s, .missingModifiers s' | .extraModifiers s, .extraModifiers s' => s == s'
  | .namespaceDiffers r t, .namespaceDiffers r' t' =>
    isExtensionOf r'.components t'.components r.components t.components
  | .universeOrder r t, .universeOrder r' t' =>
    isExtensionOf r'.reverse t'.reverse r.reverse t.reverse
  | .variableOrder r t, .variableOrder r' t' => isExtensionOf r'.toList t'.toList r.toList t.toList
  | .variableShadowed v w, .variableShadowed v' w' => v == v' && w == w'
  | _, _ => false

/-! ## Tolerance -/

-- Which divergences are acceptable. The `extra...` are about what is there already in an ancestor
-- of the scope we want: this is often harmless, while ending scopes to be rid of it changes more of
-- the source.
structure Tolerance where
  extraModifiers := false
  extraUniverses := false
  -- This matters only where universes are given explicitly, as in `foo.{0, 1}`.
  universeOrder := false
  -- This includes `open scoped`.
  extraOpens := false
  extraOptions := false
  -- Variables which are included are never tolerated, as they are in every theorem.
  extraVariables := false
  -- Whether our own commands may open more than wanted, if they read better then: `open Set Finset`
  -- also opens `Set.Finset`. This includes `open scoped`.
  addedOpens := false
deriving Inhabited, Repr

def Tolerance.exact : Tolerance := {}

-- The namespace and section modifiers must be right, but there can be more of the rest.
def Tolerance.default : Tolerance where
  extraUniverses := true
  universeOrder := true
  extraOpens := true
  extraOptions := true
  extraVariables := true
  addedOpens := true

def Tolerance.allows (t : Tolerance) : Divergence → Bool
  | .extra (.declareUniverse _) => t.extraUniverses
  | .extra (.open _) | .extra (.activate _) => t.extraOpens
  | .extra (.setOption ..) => t.extraOptions
  | .extra (.declareVariable _) => t.extraVariables
  | .extraModifiers _ => t.extraModifiers
  | .universeOrder .. => t.universeOrder
  | _ => false

/-! ## Comparing scopes -/

-- Whether what `change` changes is there: a variable must be declared before it can be changed.
def ScopeCapsule.isReadyFor (scope : ScopeCapsule) : ScopeChange → Bool
  | .changeVariable v _ => scope.vars.any (·.isLike v)
  | _ => true

-- What `reached` has beyond `target`, as changes.
def ScopeCapsule.extraChanges (reached target : ScopeCapsule) : Array ScopeChange :=
  (target.changesTo reached).filter fun
    -- The other binder, or value, is missing.
    | .changeVariable _ .binder => false
    | .setOption k _ => (target.userOpts.find? k).isNone
    | _ => true

-- The variables whose names, as `target` uses them, refer to variables which are not targeted
-- instead, each with the latter.
private def ScopeCapsule.shadowedVars (reached target : Array Var) : Array (Var × Var) := Id.run do
  let { inScope, new, .. } := alignVars reached target
  let mut shadowed := #[]
  for h : i in 0...inScope.size do
    let (_, some v) := inScope[i] | continue
    let later := inScope.extract (i + 1)
    -- If `target` shadows it too, then its name should not refer to it.
    if later.any (·.2.any (·.hasSameName v)) || new.any (·.hasSameName v) then continue
    if let some (other, _) := later.findRev? (·.1.hasSameName v) then
      shadowed := shadowed.push (v, other)
  return shadowed

-- How `reached` differs from `target`.
def ScopeCapsule.divergencesFrom (reached target : ScopeCapsule) : Array Divergence :=
  Id.run do
  let mut divergences := #[]
  unless reached.currNamespace == target.currNamespace do
    divergences := divergences.push <|
      .namespaceDiffers reached.currNamespace target.currNamespace
  let missing := target.toSectionModifiers \ reached.toSectionModifiers
  if missing.isModified then divergences := divergences.push (.missingModifiers missing)
  let extra := reached.toSectionModifiers \ target.toSectionModifiers
  if extra.isModified then divergences := divergences.push (.extraModifiers extra)
  -- If a variable is not declared, that says enough.
  for change in (reached.changesTo target).filter reached.isReadyFor do
    divergences := divergences.push (.missing change)
  for change in reached.extraChanges target do
    -- This is due to the namespace, and so if it is not wanted, `namespaceDiffers` says so.
    if let .activate ns := change then
      if ns.isPrefixOf reached.currNamespace then continue
    divergences := divergences.push (.extra change)
  let both := reached.levelNames.inter target.levelNames
  let both' := target.levelNames.inter reached.levelNames
  unless both == both' do divergences := divergences.push (.universeOrder both both')
  unless (alignVars reached.vars target.vars).isOrdered do
    divergences := divergences.push (.variableOrder reached.vars target.vars)
  return divergences ++ (shadowedVars reached.vars target.vars).map fun (v, other) =>
    .variableShadowed v other

-- How each scope of `reached` differs from the same one of `target`, leaving out what already is so
-- in a scope outside of it.
def StackCapsule.divergencesFrom (reached target : StackCapsule) :
    Array (StackCapsule.Element × Array Divergence) := Id.run do
  let mut found := #[]
  for (r, t) in reached.elements.zip target.elements do
    let new := (r.scope.divergencesFrom t.scope).filter fun divergence =>
      !found.any fun (_, outer) => outer.any (·.covers divergence)
    found := found.push (t, new)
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
    | .declareVariable v | .changeVariable v .binder => v.toMessageData
    | .changeVariable v .included => m!"include {v.ref}"
    | .changeVariable v .omitted => m!"omit {v.ref}"

def SectionModifiers.toMessageData (s : SectionModifiers) : MessageData :=
  match Unhygienic.run s.toSyntax? with
  | some stx => m!"{stx} section"
  | none => m!"section"

def ScopeHeader.toMessageData : ScopeHeader → MessageData
  | .namespace part => m!"namespace {part}"
  | .section none modifiers => modifiers.toMessageData
  | .section (some name) modifiers => m!"{modifiers.toMessageData} {name}"

-- The scope as one would refer to it, with all of its namespace.
def StackCapsule.Element.toMessageData (element : StackCapsule.Element) : MessageData :=
  let ns := element.scope.currNamespace
  match element.header with
  | .namespace _ => m!"`namespace {ns}`"
  | header@(.section ..) =>
    if ns.isAnonymous then m!"`{header.toMessageData}`" else m!"`{header.toMessageData}` in `{ns}`"

def Divergence.isExtra : Divergence → Bool
  | .extra _ | .extraModifiers _ => true
  | _ => false

-- For what is extra, this is just that, as it is listed together.
def Divergence.toMessageData : Divergence → MessageData
  | .extra change => m!"{change}"
  | .extraModifiers modifiers => modifiers.toMessageData
  | .missing (.changeVariable v .binder) =>
    m!"[DRAFT] The variable `{v.ref}` is not as in{indentD v.toMessageData}"
  | .missing change => m!"[DRAFT] The scope does not have{indentD m!"{change}"}"
  | .missingModifiers modifiers =>
    m!"[DRAFT] The scope is not in a `{modifiers.toMessageData}`"
  | .namespaceDiffers reached target => m!"[DRAFT] The namespace is `{reached}`, not `{target}`"
  | .universeOrder reached target =>
    let names (us : List Name) := m!" ".joinSep (us.reverse.map (m!"{·}"))
    m!"[DRAFT] The universes are in the order `{names reached}`, not `{names target}`. This \
      matters only where they are given explicitly."
  | .variableOrder reached target =>
    let vars (vs : Array ScopeCapsule.Var) :=
      indentD (m!"\n".joinSep (vs.toList.map (·.toMessageData)))
    m!"[DRAFT] The variables are{vars reached}\ninstead of{vars target}"
  | .variableShadowed v other =>
    m!"[DRAFT] The name of{indentD v.toMessageData}\nrefers to another variable instead, declared \
      later:{indentD other.toMessageData}"

end ImportGraph.Splice
