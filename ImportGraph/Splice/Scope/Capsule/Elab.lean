/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Parser
public import ImportGraph.Splice.Scope.Divergence

import ImportGraph.Splice.Scope.Capsule.Syntax
import ImportGraph.Splice.Scope.ActiveScopes

/-!
# Translating scope specifications

> "Translating reified syntax into a scope capsule. Certain things that are not known, such as
> namespaces, should be reported here, and not make it into the scope capsule."

`ScopeCapsule.ofSyntax?` only reads the syntax. `elabScopeStx` also checks what can be checked
without being in the scope. Variables cannot, as they are elaborated in the scope, and nor can the
values of options, which Lean checks when setting them.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice.Scope

open ImportGraph.Splice

-- The scope which `stx` specifies, without what is not known here, and the divergences this causes.
def elabScopeStx (stx : TSyntax ``scopeStx) :
    CommandElabM (ScopeCapsule × Array Divergence) := do
  let some scope := ScopeCapsule.ofSyntax? stx
    | throwErrorAt stx "Malformed scope specification"
  let env ← getEnv
  -- > "But recall e.g. `namespace Foo open @Foo`"
  -- Entering a namespace creates it, and those it is in.
  let isKnown (ns : Name) := env.isNamespace ns || ns.isPrefixOf scope.currNamespace
  let mut divergences := #[]
  let mut levelNames := []
  for u in scope.levelNames.reverse do
    if levelNames.contains u then
      divergences := divergences.push (.missing (.declareUniverse u) .universeAlreadyDeclared)
    else levelNames := u :: levelNames
  let mut openDecls := []
  for d in scope.openDecls.reverse do
    match d with
    | .simple ns hidden =>
      unless isKnown ns do
        divergences := divergences.push (.missing (.open d) (.unknownNamespace ns))
        continue
      -- There is no need to hide what does not exist.
      let (hidden, unknown) := hidden.partition fun n => env.contains (ns ++ n)
      for n in unknown do
        divergences := divergences.push (.missing (.open d) (.unknownDeclaration (ns ++ n)))
      openDecls := .simple ns hidden :: openDecls
    | .explicit _ declName =>
      if env.contains declName then openDecls := d :: openDecls
      else
        let ns := declName.getPrefix
        divergences := divergences.push <| .missing (.open d) <|
          if ns.isAnonymous || isKnown ns then .unknownDeclaration declName
          else .unknownNamespace ns
  for ns in scope.extraActiveScopes do
    unless isKnown ns do
      divergences := divergences.push (.missing (.activate ns) (.unknownNamespace ns))
  let activeScopes := scope.activeScopes.filter isKnown
  let knownOptions ← getOptionDecls
  let mut userOpts := {}
  for (k, v) in scope.userOpts do
    if knownOptions.contains k then userOpts := userOpts.insert k v
    else divergences := divergences.push (.missing (.setOption k v) (.unknownOption k))
  return ({ scope with levelNames, openDecls, activeScopes, userOpts }, divergences)

end ImportGraph.Splice.Scope
