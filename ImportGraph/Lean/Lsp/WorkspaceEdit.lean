/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Lsp.Capabilities

/-!
# Additional Utilities for `WorkspaceEdit`s
-/

open Lean Lsp

public section

namespace ImportGraph.Lean.Lsp

open ImportGraph

/-- The response received from a `workspace/applyEdit` request, i.e. the result of attempting to
apply it.

[reference](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#applyWorkspaceEditResult) -/
structure ApplyWorkspaceEditResult where
  /-- Whether the edit was applied. -/
  applied : Bool
  /-- An optional human-readable reason why the edit was not applied. -/
  failureReason? : Option String := none
  /-- The index of the change in `documentChanges` that failed, if the client reports it. -/
  failedChange? : Option Nat := none
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- The parameters of a `window/showDocument` request, which asks the editor to show a document.
These parameters are also taken by the infoview's `EditorApi.showDocument`.

[reference](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#window_showDocument) -/
structure ShowDocumentParams where
  /-- The URI of the document to show. -/
  uri : DocumentUri
  /-- Whether to show the document in an external program, such as a web browser. -/
  external? : Option Bool := none
  /-- Whether the editor showing the document should take focus. -/
  takeFocus? : Option Bool := none
  /-- A range to select in the document, if it is a text document. -/
  selection? : Option Range := none
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- Annotates the given `DocumentChange` (and all of its edits, if applicable) with
`annotationId`. Overwrites any existing annotations. -/
def DocumentChange.annotateWith (annotationId : String) : DocumentChange → DocumentChange
  | .create c => .create { c with annotationId? := annotationId }
  | .rename r => .rename { r with annotationId? := annotationId }
  | .delete d => .delete { d with annotationId? := annotationId }
  | .edit e => .edit { e with edits := e.edits.map ({ · with annotationId? := annotationId }) }

/-- Whether `e` does not change anything. -/
def TextEdit.isTrivial (e : TextEdit) : Bool :=
  e.newText.isEmpty && e.range.start == e.range.end

namespace WorkspaceEdit

/-- A workspace edit which creates the file at `uri` with contents `content`.

Note that if the file already exists, the result depends on the editor (e.g. VS Code refuses the
creation, but neovim overwrites the file). -/
def createFile (uri : DocumentUri) (content : String := "") : WorkspaceEdit where
  documentChanges? := Id.run do
    let mut changes := #[.create { uri }]
    unless content.isEmpty do
      changes := changes.push <| .edit {
        textDocument := { uri }
        edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := content }] }
    return some changes

/-- A workspace edit which inserts `text` at `pos` in the existing file at `uri`.

Note that `pos` will be interpreted in terms of the contents of the file in the editor's buffer at
the time the edit is applied, which may differ from its contents on disk if unsaved. -/
def insertTextAt (uri : DocumentUri) (pos : Lsp.Position) (text : String) : WorkspaceEdit where
  documentChanges? := some #[
    .edit {
      textDocument := { uri }
      edits := #[{ range := ⟨pos, pos⟩, newText := text }] }]

/-- If `edit` has no `documentChanges?`, copies the text edits in `edit.changes?` there as
unversioned `TextDocumentEdit`s. Otherwise, `edit` is left as it is.

Clients prefer the more featureful `documentChanges?` to `changes?` when supported (and ignore
`changes?` in that case). Copying allows us to attempt to use those LSP features (namely,
annotation, which the lean extension drops from `changes?`, and resource operations) in case the
edit was constructed using the old `changes?`, even though most editors support `documentChanges?`.
We leave `changes?` in place for older editors. -/
def copyChangesToDocumentChanges (edit : WorkspaceEdit) : WorkspaceEdit :=
  match edit.documentChanges?, edit.changes? with
  | none, some changes =>
    let documentChanges := changes.foldl (init := #[])
      fun acc uri edits => acc.push <| .edit { textDocument := { uri }, edits }
    { edit with documentChanges? := some documentChanges }
  | _, _ => edit

/-- All the changes of `edit` as `DocumentChange`s: those in `documentChanges?` if it is present,
and otherwise those in `changes?`. -/
def allDocumentChanges (edit : WorkspaceEdit) : Array DocumentChange :=
  edit.copyChangesToDocumentChanges.documentChanges?.getD #[]

/-- Annotates every change in `edit` with the change annotation `annotationId`. (Overwrites any
existing annotations of the changes and drops all previous `changeAnnotations?`.)

If there are no `documentChanges?`, copies `changes?` there first (see
`copyChangesToDocumentChanges`), since annotations of edits in `changes?` may be ignored.
`changes?` itself is not annotated. -/
def annotateWith (annotationId : String) (annotation : ChangeAnnotation) (edit : WorkspaceEdit)
    : WorkspaceEdit :=
  let edit := edit.copyChangesToDocumentChanges
  { edit with
    documentChanges? := edit.documentChanges?.map (·.map (·.annotateWith annotationId))
    changeAnnotations? := Id.run do
      -- Check that there is a change.
      if let some arr := edit.documentChanges? then
        if arr.any (!· matches .edit { edits := #[], .. }) then
          return some {(annotationId, annotation)}
      return none
    }

/-- The annotation ID used by `requireConfirmation`. -/
def confirmationAnnotationId : String := "ImportGraph.needsConfirmation"

/-- Marks every change in `edit` as needing editor preview confirmation by the user before it is
applied. `label` is shown in hovers and when grouping edits. See `annotateWith`.

An editor which does not support change annotations might still apply the edit without asking. See
`confirmationUnsupportedReason?`. -/
@[inline] def requireConfirmation (edit : WorkspaceEdit) (label : String)
    (description? : Option String := none) : WorkspaceEdit :=
  edit.annotateWith confirmationAnnotationId
    { label, needsConfirmation := true, description? }

/-- Serializes `edit`, writing `"version": null` into every `textDocument` which has no version.

TODO: This and its related functions should be removed without deprecation once
[lean4#17154](https://github.com/leanprover/lean4/pull/17154) propagates to `ImportGraph`, as it
will be unnecessary. -/
def _toJsonWithNullVersions (edit : WorkspaceEdit) : Json := Id.run do
  let json := toJson edit
  let .ok (changes : Array Json) := json.getObjValAs? (Array Json) "documentChanges" | return json
  let changes := changes.map fun change =>
    match change.getObjVal? "textDocument" with
    | .ok doc => if (doc.getObjVal? "version").isOk then change else
        change.setObjVal! "textDocument" (doc.setObjVal! "version" .null)
    | .error _ => change
  return json.setObjVal! "documentChanges" (toJson changes)

/-- Whether some change in `edit` needs confirmation in the editor preview by the user. -/
def needsConfirmation (edit : WorkspaceEdit) : Bool :=
  edit.changeAnnotations?.any (·.any fun _ a => a.needsConfirmation)

/-- Returns a reason why a client with capabilities `caps` cannot apply `edit` as intended, or
`none` if it can. Whether it can ask for the confirmation `edit` needs is separate (see
`confirmationUnsupportedReason?`).

When `needsApplyEdit := true` (the default), also checks `workspace.applyEdit?`.
-/
def unsupportedReason? (caps : ClientCapabilities) (edit : WorkspaceEdit) (needsApplyEdit := true)
    : Option String := do
  let workspace := caps.workspace?.getD {}
  let editCaps := workspace.workspaceEdit?.getD {}
  unless !needsApplyEdit || workspace.applyEdit?.getD false do
    return "The editor does not support edits requested by the Lean server."
  -- Every editor which applies edits supports `changes?`.
  if let some changes := edit.documentChanges? then
    unless editCaps.documentChanges?.getD false do
      -- The editor uses `changes?` instead if it is present.
      if edit.changes?.isSome then none
      return "The editor does not support this kind of edit (`documentChanges`)."
    let resourceOps := editCaps.resourceOperations?.getD #[]
    for change in changes do
      let kind? := match change with
        | .create _ => some "create" | .rename _ => some "rename" | .delete _ => some "delete"
        | .edit _ => none
      if let some kind := kind? then
        unless resourceOps.contains kind do
          return s!"The editor does not support file operations of kind `{kind}`."
  none

/-- Why an edit annotated to require confirmation in the editor preview might be ignored by the
client. Returns `none` if no edit in `edit` actually requires confirmation, or if the edit will
(likely) be successfully displayed in the editor preview for confirmation. -/
def confirmationUnsupportedReason? (caps : ClientCapabilities) (edit : WorkspaceEdit) :
    Option String := do
  unless edit.needsConfirmation do none
  let editCaps := (caps.workspace?.bind (·.workspaceEdit?)).getD {}
  -- Without support for `documentChanges`, the editor can only use `changes?`, whose edits
  -- `annotateWith` does not annotate.
  if editCaps.changeAnnotationSupport?.isNone ||
      edit.documentChanges?.isSome && !editCaps.documentChanges?.getD false then
    return "The editor cannot ask for confirmation before applying this edit."
  -- `changes?` is only used without `documentChanges?`, and vscode-languageclient drops the
  -- annotations of the edits in it (see `copyChangesToDocumentChanges`).
  let needsConfirmation (textEdit : TextEdit) := textEdit.annotationId?.any fun id =>
    edit.changeAnnotations?.any (·[id]?.any (·.needsConfirmation))
  if edit.documentChanges?.isNone &&
      edit.changes?.any (·.any fun _ edits => edits.any needsConfirmation) then
    return "The editor may not ask for confirmation of the edits in `changes`."
  none

/-- The files which `edit` would create only if they do not already exist (i.e. whose associated
`.create` edits lack the `overwrite` or `ignoreIfExists` options). -/
def exclusivelyCreatedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => if c.options?.any (fun o => o.overwrite || o.ignoreIfExists) then files else
        files.insert c.uri
    | _ => files

/-- The files touched in any way by `edit`. Note that this does not check that the edits are
nontrivial (i.e. trivial edits still count as "touching" the file). For renames, this includes both
the old and new files. -/
def touchedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .edit e => files.insert e.textDocument.uri
    | .create c => files.insert c.uri
    | .rename r => (files.insert r.oldUri).insert r.newUri
    | .delete d => files.insert d.uri

/-- The files which `edit` attempts to create. -/
def createdFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => files.insert c.uri
    | _ => files

/-- The files which `edit` attempts to delete. -/
def deletedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .delete d => files.insert d.uri
    | _ => files

/-- The new names of the files renamed by `edit`. -/
def renameTargets (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .rename r => files.insert r.newUri
    | _ => files

/-- The old names of the files renamed by `edit`. -/
def renamedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .rename r => files.insert r.oldUri
    | _ => files

/-- The nontrivial text edits of `edit`, each with the URI of the file it edits. -/
def textEdits (edit : WorkspaceEdit) : Array (DocumentUri × TextEdit) :=
  edit.allDocumentChanges.flatMap fun
    | .edit e => e.edits.filterMap fun te => if te.isTrivial then none else (e.textDocument.uri, te)
    | _ => #[]

/-- The files modified by `edit` via an actual (nontrivial) `TextEdit`. File creations, deletions,
and renames per se are not counted. -/
def textEditedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun
    | acc, .edit e => e.edits.foldl (init := acc) fun acc te =>
      if te.isTrivial then acc else acc.insert e.textDocument.uri
    | acc, _ => acc

/-- The start of the topmost change made by `edit` to the first file it changes. (File deletions
are ignored.)

Note that this is intended to produce a location that is still meaningful to jump to
after the edit has been applied despite being computed from pre-edit locations, since nothing is
expected to have changed before the first edit (barring unsaved changes in the editor). -/
def firstEditLocation? (edit : WorkspaceEdit) : Option Location := do
  let changes := edit.allDocumentChanges
  -- The first document changed so far, under its current name, and the start of the topmost change
  -- to its text. Both are reset when that document is deleted.
  let mut uri? : Option DocumentUri := none
  let mut start? : Option Lsp.Position := none
  -- The index of the change which first changed `uri?`. If `uri?` is deleted, the changes after it
  -- are looked at again, since they might change another document.
  let mut first := 0
  let mut i := 0
  while h : i < changes.size do
    if uri?.isNone then first := i
    match changes[i] with
    | .edit e =>
      for te in show Array TextEdit from e.edits do
        if !te.isTrivial && uri?.all (· == e.textDocument.uri) then
          uri? := e.textDocument.uri
          if start?.all (te.range.start < ·) then start? := te.range.start
    | .create c =>
      if uri?.all (· == c.uri) then
        uri? := c.uri
        start? := some ⟨0, 0⟩
    | .rename r =>
      if uri? == r.oldUri then
        uri? := r.newUri
      else if uri?.all (· == r.newUri) then
        uri? := r.newUri
        start? := none
    | .delete d =>
      if uri? == d.uri then
        uri? := none
        start? := none
        i := first
    i := i + 1
  let start := start?.getD ⟨0, 0⟩
  return { uri := ← uri?, range := ⟨start, start⟩ }

/-- The files which `edit` creates, renames (including both old and new names), or deletes. Does
not include files which are only edited. -/
def resourceOperationFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => files.insert c.uri
    | .rename r => (files.insert r.oldUri).insert r.newUri
    | .delete d => files.insert d.uri
    | .edit _ => files

/-- A [codicon](https://microsoft.github.io/vscode-codicons/dist/codicon.html) for what `edit`
does to files, if applicable:

* `new-file` if `edit` only creates files. (It is allowed to modify the files it creates.)
* `trash` if `edit` only deletes files.
* `diff-renamed` if `edit` only renames files.
* Otherwise, `diff-single` if it changes one file, and `diff-multiple` if it changes multiple.

Note: trivial text edits (empty range and empty `newText`) do not count. -/
def codicon? (edit : WorkspaceEdit) : Option String := Id.run do
  let created := edit.createdFiles
  let deleted := edit.deletedFiles
  let renamed := edit.renameTargets
  let modified := edit.textEditedFiles
  let files := modified ∪ created ∪ deleted ∪ renamed
  if files.isEmpty then return none
  if !created.isEmpty && deleted.isEmpty && renamed.isEmpty && modified.all created.contains then
    return "new-file"
  if !deleted.isEmpty && created.isEmpty && renamed.isEmpty && modified.isEmpty then
    return "trash"
  if !renamed.isEmpty && created.isEmpty && deleted.isEmpty && modified.isEmpty then
    return "diff-renamed"
  return if files.size == 1 then "diff-single" else "diff-multiple"

/-- For every `TextEdit` in `documentChanges?`, sets the version to `newVersionOf?` its targeted
document's URI, unless it already has one. (Edits in `changes?` cannot have a version, and are left
as they are.)

Note that vscode-languageclient does not apply an edit if one of its versions differs from the
version of the document open in the editor. This therefore allows updating the versions once
they're known to encourage failing if out-of-date. -/
def fillMissingVersions (edit : WorkspaceEdit) (newVersionOf? : DocumentUri → Option Nat)
    : WorkspaceEdit :=
  { edit with
    documentChanges? := edit.documentChanges?.map (·.map fun
      | .edit e =>
        -- Note: these should be changed to `version` after lean4#17154.
        if e.textDocument.version?.isNone then
          .edit { e with textDocument := { e.textDocument with
            version? := newVersionOf? e.textDocument.uri } }
        else .edit e
      | change => change) }

/-- Whether `edit.documentChanges?` has a text edit to a document without a version.

Lean core's `ToJson` omits the version of such an edit, where LSP requires `"version": null`, and
vscode-languageclient then rejects the whole edit. `_toJsonWithNullVersions` works around this where
we serialize the edit ourselves, but not where Lean core does, as for the edit of a code action.

TODO: remove along with `_toJsonWithNullVersions`. -/
def _hasUnversionedTextEdits (edit : WorkspaceEdit) : Bool :=
  edit.documentChanges?.any (·.any fun
    | .edit e => e.textDocument.version?.isNone
    | _ => false)

end WorkspaceEdit

/-- Serializes `p`, using `WorkspaceEdit._toJsonWithNullVersions` for `p.edit`.

TODO: remove along with `WorkspaceEdit._toJsonWithNullVersions`. -/
def ApplyWorkspaceEditParams._toJsonWithNullVersions (p : ApplyWorkspaceEditParams) : Json :=
  (toJson p).setObjVal! "edit" p.edit._toJsonWithNullVersions

end ImportGraph.Lean.Lsp
