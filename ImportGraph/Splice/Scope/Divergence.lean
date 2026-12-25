/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Change

import ImportGraph.Lean.Scope
import ImportGraph.Splice.Scope.Capsule.Capture
import ImportGraph.Splice.Scope.Capsule.Syntax

/-!
# Divergences

A `Divergence` is a way in which the scope we get is not the one we want. Every stage records its
own: translating a scope specification, choosing what to do from an ancestor, and elaborating
commands. They stay data until they are reported, and a `Tolerance` says which of them matter.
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
  -- The command for it logs an error.
  | rejected (messages : Array Message)
  -- The command for it does something else (too).
  | otherEffect (effect : Array ScopeChange)

inductive Divergence where
  -- This change is not made.
  | missing (change : ScopeChange) (reason : Divergence.Reason)
  -- The scope is as if this change had been made as well.
  | extra (change : ScopeChange)
  | missingModifiers (modifiers : ScopeCapsule.Section)
  | extraModifiers (modifiers : ScopeCapsule.Section)
  | namespaceDiffers (reached target : Name)
  -- These universes are in another order. (The newest is first, as in `ScopeCapsule.levelNames`.)
  | universeOrder (reached target : List Name)
  -- The variables are in another order, or a name refers to another one of them.
  | variableOrder (reached target : Array ScopeCapsule.Var)
  | notEntered (header : ScopeHeader) (messages : Array Message)
  -- The command elaborated in the scope changes the scope stack, and this is not undone.
  | commandChangesScopes

-- Whether these are about the same thing, for whatever reason.
def Divergence.isLike : Divergence → Divergence → Bool
  | .missing c _, .missing c' _ | .extra c, .extra c' => c == c'
  | .missingModifiers s, .missingModifiers s' | .extraModifiers s, .extraModifiers s' => s == s'
  | .universeOrder r t, .universeOrder r' t' => r == r' && t == t'
  | .variableOrder r t, .variableOrder r' t' => r == r' && t == t'
  | _, _ => false

/-! ## Tolerance -/

-- Which divergences are acceptable in an ancestor of the scope we want, rather than ending it.
-- Extra parts are often harmless, while ending scopes to be rid of them changes more of the source.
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
deriving Inhabited, Repr

def Tolerance.exact : Tolerance := {}

-- The namespace and section modifiers must be right, but there can be more of the rest.
def Tolerance.default : Tolerance where
  extraUniverses := true
  universeOrder := true
  extraOpens := true
  extraOptions := true
  extraVariables := true

def Tolerance.allows (t : Tolerance) : Divergence → Bool
  | .extra (.declareUniverse _) => t.extraUniverses
  | .extra (.open _) | .extra (.activate _) => t.extraOpens
  | .extra (.setOption ..) => t.extraOptions
  | .extra (.declareVariable _) => t.extraVariables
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

-- How `reached` differs from `target`. `reason?` says why changes are not made, if we know.
def ScopeCapsule.divergencesFrom (reached target : ScopeCapsule)
    (reason? : ScopeChange → Option Divergence.Reason := fun _ => none) : Array Divergence :=
  Id.run do
  let mut divergences := #[]
  unless reached.currNamespace == target.currNamespace do
    divergences := divergences.push <|
      .namespaceDiffers reached.currNamespace target.currNamespace
  let missing := target.toSection \ reached.toSection
  if missing.isModified then divergences := divergences.push (.missingModifiers missing)
  let extra := reached.toSection \ target.toSection
  if extra.isModified then divergences := divergences.push (.extraModifiers extra)
  for change in reached.changesTo target do
    divergences := divergences.push (.missing change ((reason? change).getD .cannotBeWritten))
  divergences := divergences ++ (reached.extraChanges target).map .extra
  let both := reached.levelNames.filter target.levelNames.contains
  let both' := target.levelNames.filter reached.levelNames.contains
  unless both == both' do divergences := divergences.push (.universeOrder both both')
  unless (alignVars reached.vars target.vars).isOrdered do
    divergences := divergences.push (.variableOrder reached.vars target.vars)
  return divergences

/-! ## Messages -/

def ScopeCapsule.Var.toMessageData (v : ScopeCapsule.Var) : MessageData :=
  -- Without the whitespace and comments after it in the source.
  match Unhygienic.run (ScopeCapsule.Var.toVariableSyntax? #[v]) with
  | some stx => m!"{stx}"
  | none => m!"variable {v.srcDecl}"

instance : ToMessageData ScopeChange where
  toMessageData
    | .declareUniverse u => m!"universe {u}"
    | .open d => m!"open {d}"
    | .activate ns => m!"open scoped {ns}"
    | .setOption k v => m!"set_option {k} {v}"
    | .declareVariable v | .changeVariable v .binder => v.toMessageData
    | .changeVariable v .included => m!"include {(v.id?.map (·.2.raw)).getD v.srcDecl.raw}"
    | .changeVariable v .omitted => m!"omit {(v.id?.map (·.2.raw)).getD v.srcDecl.raw}"

private def modifiersToMessageData (s : ScopeCapsule.Section) : MessageData :=
  match Unhygienic.run s.toSyntax? with
  | some stx => m!"{stx} section"
  | none => m!"section"

-- The messages to log about a divergence.
def Divergence.toMessages : Divergence → Array (MessageSeverity × MessageData)
  | .missing change reason => match reason with
    | .unknownNamespace ns => #[(.error, m!"Unknown namespace `{ns}`")]
    | .unknownDeclaration declName => #[(.error, m!"[DRAFT] Unknown declaration `{declName}`")]
    | .unknownOption name => #[(.error, m!"[DRAFT] Unknown option `{name}`")]
    | .universeAlreadyDeclared => #[(.error, m!"[DRAFT] This universe is declared twice")]
    | .notDeclared => #[]
    | .cannotBeWritten =>
      #[(.error, m!"[DRAFT] There is no command for{indentD (toMessageData change)}")]
    -- Lean's messages say what is wrong.
    | .rejected messages => messages.map fun msg => (msg.severity, msg.data)
    | .otherEffect effect =>
      #[(.error, m!"[DRAFT] Could not get{indentD (toMessageData change)}\nas the command for it \
        does{indentD (m!"\n".joinSep (effect.toList.map toMessageData))}")]
  | .extra change =>
    #[(.warning, m!"[DRAFT] The scope also has{indentD (toMessageData change)}")]
  | .missingModifiers modifiers =>
    #[(.warning, m!"[DRAFT] The scope is not in a `{modifiersToMessageData modifiers}`")]
  | .extraModifiers modifiers =>
    #[(.warning, m!"[DRAFT] The scope is in a `{modifiersToMessageData modifiers}`")]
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
  | .notEntered _ messages => messages.map fun msg => (msg.severity, msg.data)
  | .commandChangesScopes =>
    #[(.warning, m!"[DRAFT] The command changes the scope, which is not (yet) undone")]

end ImportGraph.Splice
