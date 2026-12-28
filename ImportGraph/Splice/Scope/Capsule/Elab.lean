/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Parser
public import ImportGraph.Splice.Scope.Capsule.Basic

import ImportGraph.Splice.Scope.Capsule.Syntax
import ImportGraph.Splice.Scope.ActiveScopes

/-!
# Translating scope specifications

`ScopeCapsule.ofSyntax?` only reads the syntax. `elabScopeStx` also checks what can be checked
without being in the scope. Variables cannot, as they are elaborated in the scope, and nor can the
values of options, which Lean checks when setting them.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph.Splice

/--
An error in interpreting a `scopeStx` specification (relative to the current environment for
namespace and declaration existence, but not relative to the current scope).
-/
inductive SpecificationError where
  | universeDeclaredTwice (name : Name)
  | openUnknownNamespace (decl : OpenDecl) (ns : Name)
  -- `declName` is what `decl` is to open, or to hide.
  | openUnknownConstant (decl : OpenDecl) (declName : Name)
  | activateUnknownNamespace (ns : Name)
  | unknownOption (name : Name)

/-- This recreates the messages Lean produces for these errors. We don't rely on them being exactly
the same anywhere; we just may as well report in a manner the user is probably familiar with. -/
def SpecificationError.toMessageData : SpecificationError → MessageData
  | .universeDeclaredTwice name => m!"a universe level named `{name}` has already been declared"
  | .openUnknownNamespace _ ns | .activateUnknownNamespace ns => m!"Unknown namespace `{ns}`"
  | .openUnknownConstant _ declName => m!"Unknown constant `{declName}`"
  | .unknownOption name => m!"Unknown option `{name}`"

/-- Validates a `ScopeCapsule`, returning a valid scope capsule -/
def ScopeCapsule.validate (env : Environment) (knownOptions : OptionDecls) (scope : ScopeCapsule) :
    ScopeCapsule × Array SpecificationError := Id.run do
  -- Entering a namespace should create it for later `open`s even if it doesn't exist yet
  let isKnown (ns : Name) := env.isNamespace ns || ns.isPrefixOf scope.currNamespace
  let mut errors := #[]
  let mut levelNames := []
  for u in scope.levelNames.reverse do
    if levelNames.contains u then
      errors := errors.push (.universeDeclaredTwice u)
    else levelNames := u :: levelNames
  let mut openDecls := []
  for d in scope.openDecls.reverse do
    match d with
    | .simple ns hidden =>
      unless isKnown ns do
        errors := errors.push (.openUnknownNamespace d ns)
        continue
      -- There is no need to hide what does not exist.
      let (hidden, unknown) := hidden.partition fun n => env.contains (ns ++ n)
      for n in unknown do
        errors := errors.push (.openUnknownConstant d (ns ++ n))
      openDecls := .simple ns hidden :: openDecls
    | .explicit _ declName =>
      if env.contains declName then openDecls := d :: openDecls
      else
        let ns := declName.getPrefix
        errors := errors.push <| if ns.isAnonymous || isKnown ns then
          .openUnknownConstant d declName else .openUnknownNamespace d ns
  for ns in scope.extraActiveScopes do
    unless isKnown ns do
      errors := errors.push (.activateUnknownNamespace ns)
  let activeScopes := scope.activeScopes.filter isKnown
  let mut userOpts := {}
  for (k, v) in scope.userOpts do
    if knownOptions.contains k then userOpts := userOpts.insert k v
    else errors := errors.push (.unknownOption k)
  return ({ scope with levelNames, openDecls, activeScopes, userOpts }, errors)

/-- Reads a scope capsule from scope specification syntax. The resulting scope capsule is
validated, and so may not contain everything the specification demanded if it encountered errors
(which are collected in the returned arra). -/
def readScopeStx (stx : TSyntax ``scopeStx)
    : CommandElabM (ScopeCapsule × Array SpecificationError) := do
  let some capsule := ScopeCapsule.ofSyntax? stx
    | throwErrorAt stx "Malformed scope specification"
  return capsule.validate (← getEnv) (← getOptionDecls)

end ImportGraph.Splice.Scope
