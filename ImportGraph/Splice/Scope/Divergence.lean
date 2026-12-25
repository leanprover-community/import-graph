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

A `Divergence` is a way in which the scope we get is not the one we want. Every stage records its
own: translating a scope specification, choosing what to do from an ancestor, and elaborating
commands. They stay data until they are reported, and a `Tolerance` says which of them matter.

Whenever the scope we get is not the one we want, there should be a divergence which says so. The
only exceptions are the order in which namespaces are opened, and how often each is.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

-- Why a change is not made.
inductive Divergence.Reason where
  | unknownNamespace (ns : Name)
  | unknownDeclaration (declName : Name)
  | unknownOption (name : Name)
  | universeAlreadyDeclared
  -- The variable to be changed is not declared, which is a divergence of its own.
  | notDeclared
  -- No command does this.
  | cannotBeWritten
  -- `command`, which is for this change, logs an error.
  | rejected (command : Command) (messages : Array Message)
  -- `command`, which is for this change, does something else (too).
  | otherEffect (command : Command) (effect : Array ScopeChange)
  -- We did not try to make it.
  | notTried

inductive Divergence where
  -- This change is not made.
  | missing (change : ScopeChange) (reason : Divergence.Reason)
  -- The scope is as if this change had been made as well, which is not our doing: it was so before
  -- we did anything, or the command elaborated in the scope did it.
  | preexisting (change : ScopeChange)
  -- The scope is as if this change had been made as well, which is our doing: that of `command?`,
  -- if it is a single command which made just this change.
  | added (change : ScopeChange) (command? : Option Command)
  | missingModifiers (modifiers : SectionModifiers)
  | extraModifiers (modifiers : SectionModifiers)
  | namespaceDiffers (reached target : Name)
  -- These universes are in another order. (The newest is first, as in `ScopeCapsule.levelNames`.)
  | universeOrder (reached target : List Name)
  -- The variables are in another order.
  | variableOrder (reached target : Array ScopeCapsule.Var)
  -- The name of `var` refers to `other`, which is not targeted, but was declared later.
  | variableShadowed (var other : ScopeCapsule.Var)
  | notEntered (header : ScopeHeader) (messages : Array Message)
  -- `command` cannot end the scopes it is for, as the innermost scope is another one, or the root
  -- scope if this is `none`.
  | notEnded (command : Command) (innermost? : Option ScopeHeader)
  -- The command elaborated in the scope changes which scopes there are, and this is not undone.
  -- (If it only changes what is in them, see `LocatedDivergence.Location.command`.)
  | scopesDiffer (reached target : List ScopeHeader)

-- Whether `r'` and `t'` only differ as `r` and `t` do, since the same is added at the end of both.
private def isExtensionOf {α} [BEq α] (r' t' r t : List α) : Bool :=
  r.isPrefixOf r' && t.isPrefixOf t' && r'.drop r.length == t'.drop t.length

-- Whether there is no need to report `inner`, for whatever reason, as `outer` is already reported
-- for the same scope or for one outside of it: what differs in a scope also does in those entered
-- from it. What was added to a scope is preexisting in these.
def Divergence.covers (outer inner : Divergence) : Bool :=
  match outer, inner with
  | .missing c _, .missing c' _
  | .preexisting c, .preexisting c' | .preexisting c, .added c' _
  | .added c _, .preexisting c' | .added c _, .added c' _ => c == c'
  | .missingModifiers s, .missingModifiers s' | .extraModifiers s, .extraModifiers s' => s == s'
  | .namespaceDiffers r t, .namespaceDiffers r' t' =>
    isExtensionOf r'.components t'.components r.components t.components
  | .universeOrder r t, .universeOrder r' t' =>
    isExtensionOf r'.reverse t'.reverse r.reverse t.reverse
  | .variableOrder r t, .variableOrder r' t' => isExtensionOf r'.toList t'.toList r.toList t.toList
  | .variableShadowed v w, .variableShadowed v' w' => v == v' && w == w'
  -- The namespaces are among the scopes.
  | .scopesDiffer .., .namespaceDiffers .. => true
  | _, _ => false

-- Where a divergence comes from.
inductive LocatedDivergence.Location where
  -- It concerns the way from one scope stack to another as a whole.
  | whole
  -- It was found when entering this scope.
  | entering (element : StackCapsule.Element)
  -- We never left this scope (the root scope if this is `none`), so if it is not as it was, then it
  -- is the command elaborated in between which changed it.
  | command (element? : Option StackCapsule.Element)
deriving BEq

-- A divergence, and where it comes from. If it concerns several scopes, this is the outermost one:
-- see `Divergence.covers`.
structure LocatedDivergence where
  divergence : Divergence
  location : LocatedDivergence.Location := .whole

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
  | .preexisting (.declareUniverse _) => t.extraUniverses
  | .preexisting (.open _) | .preexisting (.activate _) => t.extraOpens
  | .preexisting (.setOption ..) => t.extraOptions
  | .preexisting (.declareVariable _) => t.extraVariables
  | .added (.open _) _ | .added (.activate _) _ => t.addedOpens
  | .extraModifiers _ => t.extraModifiers
  | .universeOrder .. => t.universeOrder
  | _ => false

/-! ## Comparing scopes -/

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

-- How `reached` differs from `target`. `start` is the scope from which we set out to reach it.
-- `reason?` says why changes are not made, and `command?` which command made them, if we know.
def ScopeCapsule.divergencesFrom (reached target start : ScopeCapsule)
    (reason? : ScopeChange → Option Divergence.Reason := fun _ => none)
    (command? : ScopeChange → Option Command := fun _ => none) : Array Divergence :=
  Id.run do
  let mut divergences := #[]
  unless reached.currNamespace == target.currNamespace do
    divergences := divergences.push <|
      .namespaceDiffers reached.currNamespace target.currNamespace
  let missing := target.toSectionModifiers \ reached.toSectionModifiers
  if missing.isModified then divergences := divergences.push (.missingModifiers missing)
  let extra := reached.toSectionModifiers \ target.toSectionModifiers
  if extra.isModified then divergences := divergences.push (.extraModifiers extra)
  for change in reached.changesTo target do
    divergences := divergences.push (.missing change ((reason? change).getD .notTried))
  let preexisting := start.extraChanges target
  for change in reached.extraChanges target do
    -- This is due to the namespace, and so if it is not wanted, `namespaceDiffers` says so.
    if let .activate ns := change then
      if ns.isPrefixOf reached.currNamespace then continue
    divergences := divergences.push <| if preexisting.contains change then .preexisting change
      else .added change (command? change)
  let both := reached.levelNames.inter target.levelNames
  let both' := target.levelNames.inter reached.levelNames
  unless both == both' do divergences := divergences.push (.universeOrder both both')
  unless (alignVars reached.vars target.vars).isOrdered do
    divergences := divergences.push (.variableOrder reached.vars target.vars)
  return divergences ++ (shadowedVars reached.vars target.vars).map fun (v, other) =>
    .variableShadowed v other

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

-- What is there but should not be, if this is about that.
def Divergence.surplus? : Divergence → Option MessageData
  | .preexisting change => toMessageData change
  | .extraModifiers modifiers => modifiers.toMessageData
  | _ => none

-- What `command?` did beyond what it is for. These are all by the same command.
def Divergence.addedToMessageData (command? : Option Command) (changes : List ScopeChange) :
    MessageData :=
  let opened := changes.filterMap fun | .open d => some d | _ => none
  let activated := changes.filterMap fun | .activate ns => some ns | _ => none
  let subject := match command? with
    | some command => m!"`{command}`"
    | none => m!"[DRAFT] Entering the scope"
  if opened.length == changes.length then m!"{subject} also opens: {opened}"
  else if activated.length == changes.length then m!"{subject} also activates: {activated}"
  else m!"{subject} also does{indentD (m!"\n".joinSep (changes.map toMessageData))}"

-- The messages to log about a divergence.
def Divergence.toMessages : Divergence → Array (MessageSeverity × MessageData)
  | .missing change reason =>
    let shown := indentD (toMessageData change)
    match reason with
    | .unknownNamespace ns => #[(.error, m!"Unknown namespace `{ns}`")]
    | .unknownDeclaration declName => #[(.error, m!"[DRAFT] Unknown declaration `{declName}`")]
    | .unknownOption name => #[(.error, m!"[DRAFT] Unknown option `{name}`")]
    | .universeAlreadyDeclared => #[(.error, m!"[DRAFT] Declared twice:{shown}")]
    | .notDeclared => #[]
    | .cannotBeWritten => match change with
      | .open _ | .activate _ => #[(.error, m!"Cannot be written as `open` syntax:{shown}")]
      | .setOption _ value =>
        #[(.error, m!"Value `{value}` cannot be written as `set_option` syntax:{shown}")]
      | .declareVariable _ | .changeVariable _ .binder =>
        #[(.error, m!"Cannot be written as `variable` syntax:{shown}")]
      | .changeVariable _ .included =>
        #[(.error, m!"[DRAFT] Cannot be written as `include` syntax:{shown}")]
      | .changeVariable _ .omitted =>
        #[(.error, m!"[DRAFT] Cannot be written as `omit` syntax:{shown}")]
      | .declareUniverse _ =>
        #[(.error, m!"[DRAFT] Cannot be written as `universe` syntax:{shown}")]
    -- Lean's messages say what is wrong.
    | .rejected _ messages => messages.map fun msg => (msg.severity, msg.data)
    | .otherEffect command effect =>
      let effect := if effect.isEmpty then m!" nothing" else
        indentD (m!"\n".joinSep (effect.toList.map toMessageData))
      #[(.error, m!"[DRAFT] Could not get{shown}\nas `{command}` does{effect}")]
    | .notTried => match change with
      | .changeVariable v .binder => #[(.warning, m!"[DRAFT] The variable `{v.ref}` is not as in\
          {indentD v.toMessageData}")]
      | _ => #[(.warning, m!"[DRAFT] The scope does not have{shown}")]
  | .preexisting change =>
    #[(.warning, m!"[DRAFT] The scope also has{indentD (toMessageData change)}")]
  | .added change command? => #[(.warning, addedToMessageData command? [change])]
  | .missingModifiers modifiers =>
    #[(.warning, m!"[DRAFT] The scope is not in a `{modifiers.toMessageData}`")]
  | .extraModifiers modifiers =>
    #[(.warning, m!"[DRAFT] The scope is in a `{modifiers.toMessageData}`")]
  | .namespaceDiffers reached target =>
    #[(.warning, m!"[DRAFT] The namespace is `{reached}`, not `{target}`")]
  | .universeOrder reached target =>
    let names (us : List Name) := m!" ".joinSep (us.reverse.map toMessageData)
    #[(.information, m!"[DRAFT] The universes are in the order `{names reached}`, not \
      `{names target}`. This matters only where they are given explicitly.")]
  | .variableOrder reached target =>
    let vars (vs : Array ScopeCapsule.Var) :=
      indentD (m!"\n".joinSep (vs.toList.map (·.toMessageData)))
    #[(.warning, m!"[DRAFT] The variables are{vars reached}\ninstead of{vars target}")]
  | .variableShadowed v other =>
    #[(.warning, m!"[DRAFT] The name of{indentD v.toMessageData}\nrefers to\
      {indentD other.toMessageData}")]
  | .notEntered header messages =>
    if messages.isEmpty then
      #[(.error, m!"[DRAFT] There is no command to enter `{header.toMessageData}`")]
    else messages.map fun msg => (msg.severity, msg.data)
  -- Lean's own message would suggest editing the `end`, which is not in the source.
  | .notEnded command innermost? =>
    let innermost := match innermost? with
      | some header => m!"the innermost scope is `{header.toMessageData}`"
      | none => m!"there is no scope left to end"
    #[(.warning, m!"[DRAFT] `{command}` is left out, as it is not possible: {innermost}")]
  | .scopesDiffer reached target =>
    let scopes (headers : List ScopeHeader) := if headers.isEmpty then m!" none" else
      indentD (m!"\n".joinSep (headers.map (·.toMessageData)))
    #[(.warning, m!"[DRAFT] The command changes which scopes there are, which is not (yet) undone. \
      They are now{scopes reached}\ninstead of{scopes target}")]

end ImportGraph.Splice
