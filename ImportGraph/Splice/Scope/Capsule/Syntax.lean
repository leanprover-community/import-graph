/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Basic
public import ImportGraph.Splice.Scope.Capsule.Syntax.Open
public import ImportGraph.Splice.Scope.Capsule.Syntax.Options
public import ImportGraph.Splice.Scope.Capsule.Syntax.SectionModifiers
public import ImportGraph.Splice.Scope.Capsule.Syntax.Var

import ImportGraph.Splice.Scope.Capsule.Parser
import ImportGraph.Splice.Scope.ActiveScopes

open Lean Parser Elab Command

public section

namespace ImportGraph.Splice

open Scope ImportGraph.Splice ImportGraph.Splice.Lean

namespace ScopeCapsule

section universes

/-- Reifies the given level names into `universe ...` syntax if there are any. -/
def levelNamesToSyntax? {m} [Monad m] [MonadQuotation m] (levelNames : List Name) :
    m (Option (TSyntax ``Parser.Command.universe)) := do
  if levelNames.isEmpty then pure none else
    `(Parser.Command.universe| universe $(levelNames.toArray.reverse.map mkIdent)*)

/-- Reads level names from `universe ...` syntax. The resulting list matches what would be produced
in the `Scope` by elaboration (in isolation), with the last `universe` first in the list. -/
def levelNamesOfSyntax? : TSyntax ``Parser.Command.universe → Option (List Name)
  | `(Parser.Command.universe| universe $ids*) => (ids.reverse.map (·.getId)).toList
  | _ => none

end universes

section namespaces

/-- Reifies the given namespace into `namespace ...` syntax if it is not `Name.anonymous`. -/
def namespaceToSyntax? {m} [Monad m] [MonadQuotation m] (ns : Name) :
    m (Option (TSyntax ``Parser.Command.namespace)) := do
  if ns.isAnonymous then pure none else
    `(Parser.Command.namespace| namespace $(← mkIdentFromRef ns))

/-- Reads a (raw) namespace from `namespace ...` syntax. -/
def namespaceOfSyntax? : TSyntax ``Parser.Command.namespace → Option Name
  | `(Parser.Command.namespace| namespace $id) => some id.getId.eraseMacroScopes
  | _ => none

end namespaces

@[inherit_doc Splice.extraActiveScopes]
def extraActiveScopes (s : ScopeCapsule) : NameSet :=
  Splice.extraActiveScopes s.activeScopes s.currNamespace s.openDecls

/-- Reifies a `ScopeCapsule` into a `scopeStx` scope specification. See `scopeStx`. -/
def toSyntax {m} [Monad m] [MonadQuotation m] (s : ScopeCapsule) : m (TSyntax ``scopeStx) := do
  let sectionHeader ← s.toSectionModifiers.toSyntax?
  let universes ← levelNamesToSyntax? s.levelNames
  let namespaceStx ← namespaceToSyntax? s.currNamespace
  let opens ← OpenDecl.listToCmdSyntax? s.openDecls
  let extraOpenScoped ← OpenDecl.toOpenScopeCmdSyntax? s.extraActiveScopes
  let setOptions ← s.userOpts.toSyntax?
  let variables ← Var.toSyntax? s.vars
  `(scopeStx| $[$sectionHeader section]?
    $[$universes]?
    $[$namespaceStx]?
    $[$opens]?
    $[$extraOpenScoped]?
    $[$setOptions]?
    $[$variables]?)
    /- TODO: technically the variable parsing could change if a scope is opened earlier. This is
    probably important...it'll mean (1) detecting if any variable syntax is scoped (2) writing a
    more detailed parser for `scopeStx` that opens the named scopes! -/

    -- We also could account for `open (scoped) ... in variable` but it would have to be ad-hoc.

/-- Reads a `ScopeCapsule` from a `scopeStx` scope specification. -/
def ofSyntax? : TSyntax ``scopeStx → Option ScopeCapsule
  | `(scopeStx| $[$sectionHeader section]?
      $[$universes]?
      $[$namespaceStx]?
      $[$opens]?
      $[$openScoped]?
      $[$setOptions]?
      $[$vars]?) => do
    -- The following `←`'s cause the entire `ofSyntax?` to fail if we encounter malformed syntax.
    let toSectionModifiers := (← sectionHeader.mapM SectionModifiers.ofSyntax?).getD {}
    let levelNames := (← universes.mapM levelNamesOfSyntax?).getD []
    let currNamespace := (← namespaceStx.mapM namespaceOfSyntax?).getD .anonymous
    let openDecls := (← opens.mapM Lean.OpenDecl.ofCmdSyntax?).getD []
    let extraActiveScopes := (← openScoped.mapM Lean.OpenDecl.ofScopeCmdSyntax?).getD #[]
    -- The following use of `impliedActiveScopes` is acceptable (only) because this is the same way
    -- we construct the `open scoped` reified syntax in the first place.
    let activeScopes := extraActiveScopes.foldl (·.insert ·)
      (init := Scope.impliedActiveScopes currNamespace openDecls)
    let userOpts := (← setOptions.mapM Options.ofSyntax?).getD {}
    let vars := (← vars.mapM Var.ofSyntax?).getD #[]
    return {
      toSectionModifiers, levelNames, currNamespace, openDecls, activeScopes, userOpts, vars }
  | _ => none
