/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command

/-! # Extra utilities for `Lean.Elab.Command.Scope` -/

public section

namespace ImportGraph

open ImportGraph

open Lean Elab Command

/-- Whether the given scope's current section has `@[expose]`. -/
def Lean.Elab.Command.Scope.isExposed (s : Scope) : Bool :=
  s.attrs.any fun
    | `(Parser.Term.attrInstance| expose) => true
    | _ => false

/-- Displays an `OpenDecl` in pseudo-syntax, providing hovers when possible.
Does not include the `open` token. -/
def Lean.OpenDecl.toMessageData : OpenDecl → MessageData
  | .simple ns []     => m!"{ns}"
  | .simple ns except => m!"{ns} hiding {except}"
  | .explicit id decl => m!"{id} → {MessageData.ofConstName decl (fullNames := true)}"

instance : ToMessageData OpenDecl := ⟨(·.toMessageData)⟩

/-- Displays a `Scope` as a structure instance, omitting fields that hold their default values
(other than `header`). Lists are shown as stored, i.e. most recent first, and names are shown
verbatim (including macro scopes, e.g. in `varUIds`). `varDecls` is shown as the `variable` command
that would declare its binders. -/
instance : ToMessageData Scope where
  toMessageData s := Id.run do
    let mut fields : Array MessageData := #[m!"header := {repr s.header}"]
    unless s.currNamespace.isAnonymous do
      fields := fields.push m!"currNamespace := {s.currNamespace}"
    unless s.openDecls.isEmpty do
      fields := fields.push m!"openDecls := {s.openDecls}"
    unless s.levelNames.isEmpty do
      fields := fields.push m!"levelNames := {s.levelNames}"
    let mut opts : Array MessageData := #[]
    for (k, v) in s.opts do
      opts := opts.push m!"{k} := {format v}"
    unless opts.isEmpty do
      fields := fields.push m!"opts := {opts}"
    unless s.varDecls.isEmpty do
      -- Binders have no pretty printer of their own, so we print them as a `variable` command.
      let cmd := mkNode ``Parser.Command.variable
        #[mkAtom "variable", mkNullNode (s.varDecls.map (·.raw))]
      fields := fields.push m!"varDecls := {cmd}"
    unless s.varUIds.isEmpty do
      fields := fields.push m!"varUIds := {s.varUIds}"
    unless s.includedVars.isEmpty do
      fields := fields.push m!"includedVars := {s.includedVars}"
    unless s.omittedVars.isEmpty do
      fields := fields.push m!"omittedVars := {s.omittedVars}"
    if s.isNoncomputable then fields := fields.push m!"isNoncomputable := true"
    if s.isPublic then fields := fields.push m!"isPublic := true"
    if s.isMeta then fields := fields.push m!"isMeta := true"
    unless s.attrs.isEmpty do
      fields := fields.push m!"attrs := {s.attrs}"
    return .bracket "{ " (.joinSep fields.toList (m!"," ++ Format.line)) " }"

end ImportGraph
