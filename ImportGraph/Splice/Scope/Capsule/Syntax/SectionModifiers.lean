/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Basic.SectionModifiers

import ImportGraph.Splice.Scope.Capsule.Parser

open Lean Parser Elab Command

public section

namespace ImportGraph.Splice

/-- Reifies a captured section header as surface syntax (excluding the `section` token). -/
def SectionModifiers.toSyntax? {m} [Monad m] [MonadQuotation m] (s : SectionModifiers) :
    m (Option (TSyntax ``sectionHeader)) := do
  if s.isUnmodified then return none
  -- This is a hack to exploit antiquotations. `$[$foo%$tk]?` yields `foo` iff `tk.isSome`.
  let r ← getRef
  letI toDummyOptional? (b : Bool) : Option Syntax :=
    if b then some r else none
  let exposeTk := toDummyOptional? s.isExposed
  let pubTk    := toDummyOptional? s.isPublic
  let metaTk   := toDummyOptional? s.isMeta
  let ncTk     := toDummyOptional? s.isNoncomputable
  `(sectionHeader|
    $[@[expose%$exposeTk]]?
    $[public%$pubTk]?
    $[noncomputable%$ncTk]?
    $[meta%$metaTk]?)

/-- Reads a `SectionModifiers` from reified scope capsule syntax. -/
def SectionModifiers.ofSyntax? : TSyntax ``Parser.Command.sectionHeader →
    Option SectionModifiers
  | `(Parser.Command.sectionHeader|
      $[@[expose%$exposeTk]]? $[public%$pubTk]? $[noncomputable%$ncTk]? $[meta%$metaTk]?) =>
      some {
        isPublic := pubTk.isSome
        isMeta := metaTk.isSome
        isExposed := exposeTk.isSome
        isNoncomputable := ncTk.isSome
      }
  | _ => none
