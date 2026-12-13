module

public import ImportGraph.Splice.Scope.Capsule.Basic.Section
public import Lean.Data.OpenDecl
public import Lean.Data.NameMap.Basic

import ImportGraph.Splice.Scope.Capsule.Parser

open Lean Parser Elab Command

public section

namespace ImportGraph.Splice

open Scope ImportGraph.Splice

/-- Creates reified scope capsule syntax suitable for following `open`. -/
def Lean.OpenDecl.toSyntax {m} [Monad m] [MonadQuotation m]
    : OpenDecl → m (TSyntax ``reifiedOpenDecl)
  | .explicit id declName =>
    `(reifiedOpenDecl| ($(mkIdent id) → @$(mkIdent declName)))
  | .simple ns except =>
    if except.isEmpty then `(reifiedOpenDecl| @$(mkIdent ns)) else
      let except := except.toArray.map Lean.mkIdent
      `(reifiedOpenDecl| (@$(mkIdent ns) hiding $except*))

/-- Turns reified syntax for a single `open` such as `@foo.bar` into an `OpenDecl`. -/
protected def Lean.OpenDecl.ofSyntax? (openDecl : TSyntax ``reifiedOpenDecl) : Option OpenDecl :=
  match openDecl with
  | `(reifiedOpenDecl| @$id) =>
    some <| .simple id.getId []
  | `(reifiedOpenDecl| (@$id hiding $hidden*)) => do
    some <| .simple id.getId <| (hidden.map (·.getId)).toList
  | `(reifiedOpenDecl| ($id → @$decl)) =>
    -- `open` never activates scopes in these cases. See `elabOpenDecl`.
    some <| .explicit id.getId decl.getId
  | _ => none

/-- Convert `OpenDecl`s into reified `open @id₁ @id₂ ...` syntax. Returns `none` if there are none. -/
def Lean.OpenDecl.listToCmdSyntax? {m} [Monad m] [MonadQuotation m]
    (openDecls : List OpenDecl) (dedup := true) : m (Option (TSyntax ``reifiedOpenStx)) := do
  if openDecls.isEmpty then return none
  /- The outermost elements of `openDecls` are the most recent, and should come last in an `open` -/
  let revOpenDecls := openDecls.reverse
  /- Lean may duplicate open declarations occasionally due to leanprover/lean4#13353. This function
  deduplicates exactly-duplicated `OpenDecl`s by removing the later occurrences.

  The innermost elements of `openDecls` actually affect name resolution first, so we want to keep
  the first instances of duplicate elements in `revOpenDecls`, not in `openDecls`. -/
  -- TODO: consider a better approach than `eraseDups` if possible
  let revOpenDecls := if dedup then revOpenDecls.eraseDups else revOpenDecls
  -- Note that the last element of `openDecls` becomes the first element of `reifiedOpens`,
  -- since the outermost `OpenDecl` is the most recent.
  let reifiedOpens ← revOpenDecls.toArray.mapM (·.toSyntax)
  `(reifiedOpenStx| open $reifiedOpens*)

def Lean.OpenDecl.ofCmdSyntax? : TSyntax ``reifiedOpenStx → Option (List OpenDecl)
  | `(reifiedOpenStx| open $reifiedOpens*) =>
    return (← reifiedOpens.reverse.mapM OpenDecl.ofSyntax?).toList
  | _ => none

/-- Inverse lookup for `ofCmdSyntax?`, for recovering refs. -/
def Lean.OpenDecl.findSyntax? (o : OpenDecl) :
    TSyntax ``reifiedOpenStx → Option (TSyntax ``reifiedOpenDecl)
  | `(reifiedOpenStx| open $reifiedOpens*) =>
    reifiedOpens.find? (OpenDecl.ofSyntax? · |>.isEqSome o)
  | _ => none

section scopes

/-- Converts the extra active scopes into reified `open scoped` syntax. -/
def Lean.OpenDecl.toOpenScopeCmdSyntax? {m} [Monad m] [MonadQuotation m] (scopes : NameSet)
    : m (Option (TSyntax ``reifiedOpenScopedStx)) := do
  if scopes.isEmpty then return none
  let scopes ← scopes.toArray.mapM fun n => `(reifiedSimpleOpenIdent| @$(mkIdent n))
  `(reifiedOpenScopedStx| open scoped $scopes*)

def Lean.OpenDecl.ofScopeCmdSyntax? : TSyntax ``reifiedOpenScopedStx → Option (Array Name)
  | `(reifiedOpenScopedStx| open scoped $[@$openScopedDecls:ident]*) => do
    openScopedDecls.map (·.getId.eraseMacroScopes)
  | _ => none

-- Inverse lookup for `ofScopeCmdSyntax?`, for recovering refs.
def Lean.OpenDecl.findScopeSyntax? (scope : Name) : TSyntax ``reifiedOpenScopedStx → Option Ident
  | `(reifiedOpenScopedStx| open scoped $[@$openScopedDecls:ident]*) =>
    openScopedDecls.find? (·.getId.eraseMacroScopes == scope)
  | _ => none

end scopes

-- The `open` syntax for `o`, writing its namespace as `nsId`. Whether this elaborates to `o`
-- depends on how `nsId` resolves in the current scope.
def Lean.OpenDecl.toRawSyntax {m} [Monad m] [MonadQuotation m] (o : OpenDecl) (nsId : Ident) :
    m (TSyntax ``Parser.Command.openDecl) :=
  match o with
  | .simple _ [] => `(Parser.Command.openDecl| $nsId:ident)
  | .simple _ except =>
    `(Parser.Command.openDecl| $nsId:ident hiding $(except.toArray.map mkIdent)*)
  | .explicit id declName =>
    -- `open ns (x)` and `open ns renaming x → id` record `.explicit id ns.x`.
    let x := declName.updatePrefix .anonymous
    if x == id then
      `(Parser.Command.openDecl| $nsId:ident ($(mkIdent x)))
    else
      `(Parser.Command.openDecl| $nsId:ident renaming $(mkIdent x) → $(mkIdent id))
