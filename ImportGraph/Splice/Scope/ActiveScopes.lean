/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.OpenDecl
public import Lean.Elab.Command
public import Lean.Environment

import Lean.Parser.Extension
import ImportGraph.Lean.Name

open Lean

public section

namespace ImportGraph.Splice

open ImportGraph Splice Lean Elab Command

/-- An extension we can trust to always be present, whose active scopes reflect the result of
`open`s and are likely not altered separately from the rest of the scoped environment extensions by
some metaprogram. We use the parser extension. -/
@[inline] private def referenceScopedExt := Parser.parserExtension.ext

/-- The active scopes in scoped environment extensions, as determined by a reference
extension. Does not account for alterations to individual environment extensions that may
be performed by some metaprograms. -/
def Lean.Environment.activeScopes (env : Environment) : NameSet :=
  match referenceScopedExt.getState (asyncMode := .local) env |>.stateStack with
  | s :: _ => s.activeScopes
  | _ => {}

/-- The currently active scopes in scoped environment extensions. See
`Lean.Environment.activeScopes`. -/
@[inline] def getActiveScopes {m} [Monad m] [MonadEnv m] : m NameSet :=
  return (← getEnv).activeScopes

/-- The active scopes of each scope in the scope stack, innermost first (as in `getScopes`), as
determined by a reference extension. See `Lean.Environment.activeScopes`. -/
def Lean.Environment.activeScopesStack (env : Environment) : List NameSet :=
  (referenceScopedExt.getState (asyncMode := .local) env |>.stateStack).map (·.activeScopes)

-- TODO: split off and import separately in `*.Syntax.Core`?
/-- The scopes that have been opened due to the given `OpenDecl`s and the current namespace.

This assumes that the namespace and `OpenDecl`s are coming from `namespace` and `open` commands as
usual, which activate scopes during elaboration. If not, this may not be accurate. -/
def Scope.impliedActiveScopes (currNamespace : Name) (openDecls : List OpenDecl) : NameSet :=
  -- Note that each `open` that adds `.simple` activates the corresponding scopes.
  let impliedScopes : NameSet := openDecls.foldl (init := {}) fun
    | acc, .simple ns _ => if ns.isAnonymous then acc else acc.insert ns
    | acc, _ => acc
  -- When `namespace ns` happened (or whatever sequence of `namespace`s), `addScopes` traversed all
  -- prefixes of `ns`. So we expect those to be there.
  -- Note that `addScope` in `elabNamespace` does not add to the open decls, so this is necessary.
  currNamespace.foldrPrefixes (init := impliedScopes) fun n acc =>
    if n.isAnonymous then acc else acc.insert n

/-- The active scopes that are *not* implied by the given namespace and open decls. These extra
active scopes are typically produced by `open scoped`. -/
def extraActiveScopes (activeScopes : NameSet) (currNamespace : Name)
    (openDecls : List OpenDecl) : NameSet :=
  activeScopes \ Scope.impliedActiveScopes currNamespace openDecls

end ImportGraph.Splice
