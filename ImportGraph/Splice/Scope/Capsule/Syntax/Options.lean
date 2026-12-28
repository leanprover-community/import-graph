/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Options
public import ImportGraph.Lean.Syntax

import ImportGraph.Splice.Scope.Capsule.Parser

open Lean Parser Elab Command

public section

namespace ImportGraph.Splice

open Scope ImportGraph.Splice

/-- Reifies the given `Options` into `set_options ...` syntax if there are any. -/
def Lean.Options.toSyntax? {m} [Monad m] [MonadQuotation m] (opts : Options) :
    m (Option (TSyntax ``reifiedSetOptionsStx)) := do
  let mut kvs := #[]
  for (key, val) in opts do
    let some val := val.toOptionValueSyntax? | continue
    kvs := kvs.push <|← `(reifiedOptionKeyValue| $(mkIdent key) $(val.toAntiquotable))
  if kvs.isEmpty then pure none else `(reifiedSetOptionsStx| set_options $kvs,*)

/-- Reads `Options` from reified `set_options ...` syntax. -/
def Lean.Options.ofSyntax? : TSyntax ``reifiedSetOptionsStx → Option Options
  | `(reifiedSetOptionsStx| set_options $keyVals:reifiedOptionKeyValue,*) =>
    keyVals.getElems.foldlM (init := {}) fun opts keyVal => do
      let `(reifiedOptionKeyValue| $id $val) := keyVal | none
      return opts.insert id.getId.eraseMacroScopes (← DataValue.ofOptionValueSyntax? val)
  | _ => none

/-- Inverse lookup for `ofSyntax?`, for recovering refs. -/
def Lean.Options.findKeySyntax? (key : Name) : TSyntax ``reifiedSetOptionsStx → Option Ident
  | `(reifiedSetOptionsStx| set_options $keyVals:reifiedOptionKeyValue,*) =>
    keyVals.getElems.findSome? fun
      | `(reifiedOptionKeyValue| $id $_) => if id.getId.eraseMacroScopes == key then id else none
      | _ => none
  | _ => none
