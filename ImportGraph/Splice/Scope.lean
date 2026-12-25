/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Splice.Scope.Modify
public meta import ImportGraph.Splice.Scope.Capsule.Command
public meta import ImportGraph.Splice.Scope.Capsule.Elab
public meta import ImportGraph.Splice.Scope.Capsule.Syntax
public meta import ImportGraph.Splice.Scope.In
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

Copy-pasting `#scope <scope specification>` into another file, then changing `#scope` to `#scope!`,
will have the effect of resetting the scope to the given scope specification at that point. This
allows quickly jumping back and forth between different states.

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
    let (tgt, specDivergences) ← elabScopeStx scopeStx
    let ref := mkNullNode (#[tk, scopeStx] ++ inTk.toArray)
    -- The command as written, so that its whitespace and comments are kept.
    let cmdText ← match cmd.raw.getSubstring? (withLeading := false) (withTrailing := false) with
      | some text => pure text.toString
      | none => pure <| toString (← liftCoreM <| PrettyPrinter.ppCommand cmd)
    -- In the message, the command is abbreviated to (at most) the first 20 characters of its first
    -- line, and commands are separated by one newline.
    let cmdStart := ((cmdText.takeWhile (· != '\n')).take 20).copy
    let cmdPreview := if cmdStart == cmdText then cmdText else cmdStart ++ "..."
    -- The suggestion replaces the whole `#scope ... in cmd`.
    let span ← getRef
    let suggestion (texts previews : Array String) : Hint.Suggestion := {
      suggestion := .string ("\n\n".intercalate texts.toList), span? := span
      messageData? := indentD <| m!"\n".joinSep (previews.toList.map toMessageData) }
    if specDivergences.isEmpty && tgt == (← getScopeCapsule) then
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
    let { result, entering, restoring } ← runInScope tgt (elabCommand cmd)
    let entering :=
      { entering with divergences := specDivergences ++ entering.divergences }
    -- Restoring the surrounding scope has no syntax to point to, so its messages go on `tk`.
    let msgs := entering.messages .default scopeStx ++ restoring.messages .exact none
    for (msgRef?, severity, data) in msgs do
      withRef tk <| Lean.logAt (msgRef?.getD .missing) data severity
    let mut initialTexts := #[]
    for command in entering.commands do
      initialTexts :=
        initialTexts.push (toString (← liftCoreM <| PrettyPrinter.ppCommand command))
    let mut finalTexts := #[]
    for command in restoring.commands do
      finalTexts := finalTexts.push (toString (← liftCoreM <| PrettyPrinter.ppCommand command))
    let suggs ← liftCoreM <| Hint.mkSuggestionsMessage
      #[suggestion (initialTexts.push cmdText ++ finalTexts)
        (initialTexts.push cmdPreview ++ finalTexts)] ref
      (codeActionPrefix? := none) (forceList := false)
    let mut msg := m!"Integrate this scope into the surrounding source:{suggs}"
    unless msgs.isEmpty do
      let body := m!"\n".joinSep <| msgs.toList.map fun (_, severity, data) =>
        m!"{severity}: {data}"
      let collapsed ← liftCoreM <| Widget.collapsible (initiallyOpen := msgs.size ≤ 3)
        m!"Messages produced while attempting integration ({msgs.size})" body
      msg := msg ++ m!"\n\n{collapsed}"
    logInfoAt ref msg
    if let .error e := result then throw e

/--
`#scope!` resets the current scope to the scope specification given afterwards. This includes
resetting all scoped environment extensions to their initial states, as constructed at the top of
the file.

`#scope` will suggest modifying the following scope specification to the current scope.

Note that while this does manage to preserve the exported entries for downstream files, any new
scoped entries created in this file will not be activatable after `#scope!`, even though they will
still be accessible in downstream files (if not local).
-/
syntax "#scope!" (&" new" <|> (ppLine scopeStx))? : command

elab_rules : command
| `(#scope!) => do
  let h ← liftCoreM <| MessageData.hint "You can also reset the scope using"
    #[← `(command| #scope! new)]
  logWarning m!"Expected a scope specification generated by `#scope`.{h}"
| `(#scope! new) => resetScopes
-- TODO: `#scope! $scopeStx`: reset the scopes (see `resetScopes` for how scoped environment
-- extensions are reset), then set the scope described by `scopeStx`.

end Scope

end ImportGraph.Splice
