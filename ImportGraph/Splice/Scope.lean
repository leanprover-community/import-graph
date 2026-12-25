/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope.Capsule.Command
public meta import ImportGraph.Splice.Scope.Capsule.Elab
public meta import ImportGraph.Splice.Scope.Capsule.Syntax
public meta import ImportGraph.Lean.Message
public meta import ImportGraph.Splice.Scope.Messages
public meta import ImportGraph.Splice.Scope.RunInScope
public meta import ImportGraph.Widget.Collapsible
public import ImportGraph.Splice.Scope.Capsule.Parser
public meta import Lean.Meta.Tactic.TryThis

/-!
# Scope manipulation tools

This module provides utilities for fully capturing the effectful parts of the current scope
(namespaces, open declarations, options, etc.) and transporting it between modules. Specifically,
it provides `#scope`, which reifies the semantically-relevant parts of the current scope into
portable syntax capturing the current scope that may be moved between files.

This is not intended to capture `section` behavior, nor is it intended to be used for user-friendly
visibility into the current scope structure. The reified scope specification is primarily intended
to be easy to act on with metaprogramming automation. In this sense it is not trying to replace
`#where`.

## Implement

## TODO

- `#scope? (<scope specification>)` for producing appropriate Lean commands to integrate the given
  full scope specification with the current scope
-/

public meta section

open ImportGraph Lean Meta Elab Command

namespace ImportGraph.Splice

namespace Scope

/--
`#scope` reifies the current scope into syntax so that it can be transported into another file,
e.g. along with a following declaration that depends on this scope.

`#scope <scope specification> in cmd` elaborates `cmd` in the specified scope, restores the
surrounding scope, and suggests ordinary commands which do the same. If the specification matches
the surrounding scope, it suggests removing `#scope <scope specification> in`.

`#scope` will log a try-this suggestion suggesting reified syntax that matches the current scope,
or else remain silent. If the reified scope syntax no longer matches the current scope, `#scope`
suggests an updated replacement.

NOTE: `#scope` is currently in development. Soon, `#scope?` will provide more
features for suggesting new ordinary scope syntax to merge the two scopes.
-/
syntax (name := hashScope) "#scope" "?"? (scopeStx)? (ppDedent(ppLine "in" ppLine command))? : command

-- `#scope?` as a single token, so that it is highlighted as a keyword. It means `#scope ?`.
@[inherit_doc hashScope]
syntax "#scope?" (scopeStx)? (ppDedent(ppLine "in" ppLine command))? : command

macro_rules
  | `(#scope?%$tk $[$scopeStx?]? $[in $cmd?]?) => `(#scope%$tk ?%$tk $[$scopeStx?]? $[in $cmd?]?)

elab_rules : command
| `(#scope%$tk $[?%$qtk]? $[in%$inTk $cmd]?) => do
  let stx ← `(command| #scope%$tk $(← reifyScope))
  -- The suggestion replaces `#scope`, `?` and `in`, but not `cmd`.
  let span := mkNullNode (#[tk] ++ qtk.toArray ++ inTk.toArray)
  match inTk, span.getRange? with
  | some _, some range =>
    -- `in` goes on its own line, at the indentation of the line on which `#scope` starts.
    let (indent, column) := Tactic.TryThis.getIndentAndColumn (← getFileMap) range
    let text ← liftCoreM <| ({ suggestion := stx } : Tactic.TryThis.Suggestion).pretty
      (indent := indent) (column := column)
    liftCoreM <| Tactic.TryThis.addSuggestion tk (origSpan? := span)
      { suggestion := .string (text ++ "\n" ++ "".pushn ' ' indent ++ "in") }
  | _, _ => liftCoreM <| Tactic.TryThis.addSuggestion tk (origSpan? := span) stx
  if let some cmd := cmd then elabCommand cmd
| `(#scope%$tk $[?%$qtk]? $scopeStx $[in%$inTk $cmd]?) => do
  if let some qtk := qtk then
    let scopeStx' ← withRef scopeStx reifyScope
    if scopeStx.raw.structEq scopeStx' then
      logInfoAt (mkNullNode #[tk, qtk]) m!"Reified scope matches surrounding scope."
    else
      let stx ← `(command| #scope%$tk $scopeStx')
      let ref := mkNullNode #[tk, qtk, scopeStx]
      liftCoreM <| Meta.Tactic.TryThis.addSuggestion ref (origSpan? := ref) stx
        (diffGranularity := .word)
  if let some cmd := cmd then
    let (tgt, specErrors) ← elabScopeStx scopeStx
    let ref := mkNullNode (#[tk, scopeStx] ++ inTk.toArray)
    let format (cmd : Command) : CommandElabM String :=
      return toString (← liftCoreM <| PrettyPrinter.ppCommand cmd)
    -- The command as written, so that its whitespace and comments are kept.
    let cmdText ← match cmd.raw.getSubstring? (withLeading := false) (withTrailing := false) with
      | some text => pure text.toString
      | none => format cmd
    -- In the message, the command is abbreviated to (at most) the first 20 characters of its first
    -- line, and commands are separated by one newline.
    let cmdStart := ((cmdText.takeWhile (· != '\n')).take 20).copy
    let cmdPreview := if cmdStart == cmdText then cmdText else cmdStart ++ "..."
    -- The suggestion replaces the whole `#scope ... in cmd`.
    let span ← getRef
    let suggestion (texts previews : Array String) : Hint.Suggestion := {
      suggestion := .string ("\n\n".intercalate texts.toList), span? := span
      messageData? := indentD <| m!"\n".joinSep (previews.toList.map toMessageData) }
    if specErrors.isEmpty && tgt == (← getScopeCapsule) then
      elabCommand cmd
      -- The suggestion deletes `#scope ... in` up to the start of `cmd`, so that the line break
      -- before `cmd` goes too. The word-granularity diff shows the deleted text without that
      -- trailing line break (`.all` would show it as an extra, struck-through line).
      let removalSpan := match tk.getPos?, cmd.raw.getPos? with
        | some start, some stop => Syntax.ofRange ⟨start, stop⟩
        | _, _ => ref
      let removal : Hint.Suggestion := {
        suggestion := .string "", span? := removalSpan, diffGranularity := .word
        toCodeActionTitle? := some fun _ => "Remove `#scope ... in`" }
      let suggs ← liftCoreM <| Hint.mkSuggestionsMessage #[removal] ref
        (codeActionPrefix? := none) (forceList := false)
      logInfoAt ref m!"The scope specification matches the surrounding scope, so it can be \
        removed:{suggs}"
      return
    let result ← runInScope tgt (elabCommand cmd)
    -- Restoring the surrounding scope has no syntax to point to, so its messages go on `tk`.
    let ((), log) ← withRef tk <| withNewMessages do
      logSpecificationErrors scopeStx specErrors
      result.logEntering scopeStx .default
      result.logRestoring
    -- There is no part of the specification to put these on, so they are only in the message below.
    let ((), unspecified) ← withNewMessages (keep := .nothing) <|
      result.logUnspecified scopeStx .default
    -- What is only informative comes last.
    let (informative, important) :=
      (log ++ unspecified).toArray.partition (·.severity matches .information)
    let msgs := important ++ informative
    let initialTexts ← result.entering.commands.mapM format
    let finalTexts ← result.restoring.commands.mapM format
    let suggs ← liftCoreM <| Hint.mkSuggestionsMessage
      #[suggestion (initialTexts.push cmdText ++ finalTexts)
        (initialTexts.push cmdPreview ++ finalTexts)] ref
      (codeActionPrefix? := none) (forceList := false)
    let mut msg := m!"Integrate this scope into the surrounding source:{suggs}"
    unless msgs.isEmpty do
      let body := m!"\n".joinSep <| msgs.toList.map fun msg =>
        let severity := if msg.severity matches .information then "info" else toString msg.severity
        m!"{severity}: {msg.data}"
      let collapsed ← liftCoreM <| Widget.collapsible (initiallyOpen := msgs.size ≤ 3)
        m!"Messages produced while attempting integration ({msgs.size})" body
      msg := msg ++ m!"\n\n{collapsed}"
    logInfoAt ref msg
    if let .error e := result.result then throw e

end Scope

end ImportGraph.Splice
