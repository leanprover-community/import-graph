/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Lsp
public import Std.Data.TreeMap
public import Std.Data.TreeSet

/-!
# Workspace edits

Constructors of and queries about `Lean.Lsp.WorkspaceEdit`s, and the parts of the LSP protocol for
applying them, and for showing their results, which Lean core lacks or gets wrong. Everything here
is a candidate for upstreaming to Lean core; see the `TODO`s.
-/

open Lean

public section

namespace Lean.Lsp

/-- The response to a `workspace/applyEdit` request.

[reference](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#applyWorkspaceEditResult)

TODO: upstream to Lean core, which only has `ApplyWorkspaceEditParams`. -/
structure ApplyWorkspaceEditResult where
  /-- Whether the edit was applied. -/
  applied : Bool
  /-- An optional human-readable reason why the edit was not applied. -/
  failureReason? : Option String := none
  /-- The index of the change in `documentChanges` that failed, if the client reports it. -/
  failedChange? : Option Nat := none
  deriving Inhabited, ToJson, FromJson

/-- The parameters of a `window/showDocument` request, which asks the editor to show a document.
The infoview's `EditorApi.showDocument` takes the same parameters.

[reference](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#window_showDocument)

TODO: upstream to Lean core, which only has `ShowDocumentClientCapabilities`. -/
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

/-- Annotates the given `DocumentChange` (and all of its edits, if applicable) with `id`.
Overwrites any existing annotations. -/
def DocumentChange.annotateWith (id : String) : DocumentChange → DocumentChange
  | .create c => .create { c with annotationId? := id }
  | .rename r => .rename { r with annotationId? := id }
  | .delete d => .delete { d with annotationId? := id }
  | .edit e => .edit { e with edits := e.edits.map ({ · with annotationId? := id }) }

namespace WorkspaceEdit

/-- A workspace edit which creates the file at `uri` with contents `content`.

The file is not overwritten: if it already exists, the editor refuses the whole edit. -/
def createFile (uri : DocumentUri) (content : String) : WorkspaceEdit where
  documentChanges? := some #[
    .create { uri },
    .edit {
      textDocument := { uri, version? := none }
      edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := content }] }]

/-- A workspace edit which inserts `text` at `pos` in the existing file at `uri`.

Note that `pos` refers to the contents of the file in the editor at the time the edit is applied,
which may differ from its contents on disk; see the module documentation. -/
def insertText (uri : DocumentUri) (pos : Position) (text : String) : WorkspaceEdit where
  documentChanges? := some #[
    .edit {
      textDocument := { uri, version? := none }
      edits := #[{ range := ⟨pos, pos⟩, newText := text }] }]

/-- Moves the text edits in `edit.changes?` into `edit.documentChanges?`, as unversioned
`TextDocumentEdit`s after the existing document changes.

Clients which support `documentChanges` may ignore `changes` when both are present
(vscode-languageclient does), and vscode-languageclient drops the annotations of edits in
`changes`. -/
def toDocumentChanges (edit : WorkspaceEdit) : WorkspaceEdit :=
  match edit.changes? with
  | none => edit
  | some changes =>
    let documentChanges := changes.foldl (init := edit.documentChanges?.getD #[])
      fun acc uri edits => acc.push <| .edit { textDocument := { uri, version? := none }, edits }
    { edit with
      changes? := none
      documentChanges? := some documentChanges }

/-- All the changes of `edit`, as `DocumentChange`s: its `documentChanges?`, followed by its
`changes?` as unversioned `TextDocumentEdit`s (see `toDocumentChanges`). The queries below read an
edit through this, so that each handles one way of writing a change, not two. -/
def allDocumentChanges (edit : WorkspaceEdit) : Array DocumentChange :=
  edit.toDocumentChanges.documentChanges?.getD #[]

/-- Annotates every change in `edit` with the change annotation `id`, which is given the `label`,
`needsConfirmation` flag and `description?`. Overwrites any existing annotations of the changes.

Moves `changes?` into `documentChanges?` if necessary first (see `toDocumentChanges`), since
annotations of edits in `changes?` may be ignored. -/
def annotateWith (id : String) (edit : WorkspaceEdit) (label : String)
    (needsConfirmation := false)
    (description? : Option String := none) : WorkspaceEdit :=
  let edit := edit.toDocumentChanges
  { edit with
    documentChanges? := edit.documentChanges?.map (·.map (·.annotateWith id))
    changeAnnotations? := some <| (edit.changeAnnotations?.getD ∅).insert id
      { label, needsConfirmation, description? } }

/-- The annotation ID used by `requireConfirmation`. -/
def confirmationAnnotationId : String := "ImportGraph.needsConfirmation"

/-- Marks every change in `edit` as needing confirmation by the user before it is applied, with the
given `label` and `description?`. See `annotateWith`.

An editor which does not support change annotations may apply the edit without asking; see
`unsupportedReason?`. -/
@[inline] def requireConfirmation (edit : WorkspaceEdit) (label : String)
    (description? : Option String := none) : WorkspaceEdit :=
  edit.annotateWith confirmationAnnotationId label true description?

/-- Serializes `edit`, writing `"version": null` into every `textDocument` which has no version.

TODO: remove once Lean core does this itself. `ToJson VersionedTextDocumentIdentifier` omits
`version` when `version? = none`, but LSP's `OptionalVersionedTextDocumentIdentifier` (which is what
`TextDocumentEdit.textDocument` is) requires `version : integer | null`. vscode-languageclient
checks this, and throws on a `TextDocumentEdit` without a `version`. -/
def toJsonWithNullVersions (edit : WorkspaceEdit) : Json := Id.run do
  let json := toJson edit
  let .ok (changes : Array Json) := json.getObjValAs? (Array Json) "documentChanges" | return json
  let changes := changes.map fun change =>
    match change.getObjVal? "textDocument" with
    | .ok doc => if (doc.getObjVal? "version").isOk then change else
        change.setObjVal! "textDocument" (doc.setObjVal! "version" .null)
    | .error _ => change
  return json.setObjVal! "documentChanges" (toJson changes)

/-- Whether some change in `edit` needs confirmation by the user. -/
def needsConfirmation (edit : WorkspaceEdit) : Bool :=
  edit.changeAnnotations?.any (·.any fun _ a => a.needsConfirmation)

/-- Returns a reason why a client with capabilities `caps` cannot apply `edit` as intended, or
`none` if it can. -/
def unsupportedReason? (caps : ClientCapabilities) (edit : WorkspaceEdit) : Option String := do
  let workspace := caps.workspace?.getD {}
  let editCaps := workspace.workspaceEdit?.getD {}
  unless workspace.applyEdit?.getD false do
    return "The editor does not support edits requested by the Lean server."
  let some changes := edit.documentChanges? | none
  unless editCaps.documentChanges?.getD false do
    return "The editor does not support this kind of edit (`documentChanges`)."
  let resourceOps := editCaps.resourceOperations?.getD #[]
  for change in changes do
    let kind? := match change with
      | .create _ => some "create" | .rename _ => some "rename" | .delete _ => some "delete"
      | .edit _ => none
    if let some kind := kind? then
      unless resourceOps.contains kind do
        return s!"The editor does not support file operations of kind `{kind}`."
  if edit.needsConfirmation && editCaps.changeAnnotationSupport?.isNone then
    return "The editor cannot ask for confirmation before applying this edit."
  none

/-- The files which `edit` creates without overwriting them, i.e. which the editor refuses to create
if they already exist. -/
def nonOverwritingCreates (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => if c.options?.any (fun o => o.overwrite || o.ignoreIfExists) then files else
        files.insert c.uri
    | _ => files

/-- The files which `edit` touches: every file it names. These are the files of its
`TextDocumentEdit`s, even if all their text edits are trivial (see `Lean.Lsp.TextEdit.isTrivial`),
since a versioned one still names a version of its file; the files it creates or deletes; and both
the old and new names of every file it renames. -/
def touchedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .edit e => files.insert e.textDocument.uri
    | .create c => files.insert c.uri
    | .rename r => (files.insert r.oldUri).insert r.newUri
    | .delete d => files.insert d.uri

/-- The files which `edit` creates, with or without overwriting them. -/
def createdFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => files.insert c.uri
    | _ => files

/-- The files which `edit` deletes. -/
def deletedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .delete d => files.insert d.uri
    | _ => files

/-- The new names of the files which `edit` renames. -/
def renameTargets (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .rename r => files.insert r.newUri
    | _ => files

/-- Whether `e` changes nothing: it inserts nothing, and replaces nothing. -/
def _root_.Lean.Lsp.TextEdit.isTrivial (e : TextEdit) : Bool :=
  e.newText.isEmpty && e.range.start == e.range.end

/-- The nontrivial text edits of `edit`, each with the URI of the file it edits. -/
def textEdits (edit : WorkspaceEdit) : Array (DocumentUri × TextEdit) :=
  edit.allDocumentChanges.flatMap fun
    | .edit e => e.edits.filterMap fun te => if te.isTrivial then none else (e.textDocument.uri, te)
    | _ => #[]

/-- The files whose text `edit` changes: those with a nontrivial text edit (see
`Lean.Lsp.TextEdit.isTrivial`), including files which it creates or renames other files to. -/
def modifiedFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.textEdits.foldl (init := ∅) fun files (uri, _) => files.insert uri

/-- The start of the topmost change which `edit` makes to the first file it changes, if any: the
start of the file if `edit` creates it or renames a file to it, and otherwise the topmost start of
its nontrivial text edits to it. Deleting a file does not count as changing it.

This is where the change starts in the file as it is after `edit`, since a change starting at or
below a position does not move it. This assumes that the positions of all the text edits to a file
refer to its text before `edit`, as they do if they are in a single `TextDocumentEdit`, as LSP
intends. -/
def firstEditLocation? (edit : WorkspaceEdit) : Option Location := do
  let changes := edit.allDocumentChanges
  let uri ← changes.findSome? fun
    | .edit e => if e.edits.any (!·.isTrivial) then some e.textDocument.uri else none
    | .create c => some c.uri
    | .rename r => some r.newUri
    | .delete _ => none
  let replaced := changes.any fun
    | .create c => c.uri == uri
    | .rename r => r.newUri == uri
    | _ => false
  let start ← if replaced then some ⟨0, 0⟩ else
    edit.textEdits.foldl (init := none) fun start? (uri', e) =>
      if uri' != uri then start? else
      some <| start?.elim e.range.start fun start =>
        if compare e.range.start start == .lt then e.range.start else start
  return { uri, range := ⟨start, start⟩ }

/-- The files which `edit` creates, renames (by either name) or deletes. -/
def resourceOperationFiles (edit : WorkspaceEdit) : Std.TreeSet DocumentUri :=
  edit.allDocumentChanges.foldl (init := ∅) fun files change => match change with
    | .create c => files.insert c.uri
    | .rename r => (files.insert r.oldUri).insert r.newUri
    | .delete d => files.insert d.uri
    | .edit _ => files

/-- The codicon (see https://microsoft.github.io/vscode-codicons/dist/codicon.html) for what `edit`
does to files, if it does anything:

* `new-file` if it only creates files: it may modify them, but no other files;
* `trash` if it only deletes files;
* `diff-renamed` if it only renames files;
* otherwise, `diff-single` if it changes one file, and `diff-multiple` if it changes several.

A file which `edit` renames counts once, under its new name (see `renameTargets`); trivial text
edits do not count (see `modifiedFiles`). -/
def codicon? (edit : WorkspaceEdit) : Option String := Id.run do
  let created := edit.createdFiles
  let deleted := edit.deletedFiles
  let renamed := edit.renameTargets
  let modified := edit.modifiedFiles
  let files := modified.insertMany created |>.insertMany deleted |>.insertMany renamed
  if files.isEmpty then return none
  if !created.isEmpty && deleted.isEmpty && renamed.isEmpty && modified.all created.contains then
    return "new-file"
  if created.isEmpty && renamed.isEmpty && modified.isEmpty then
    return "trash"
  if created.isEmpty && deleted.isEmpty && modified.isEmpty then
    return "diff-renamed"
  return if files.size == 1 then "diff-single" else "diff-multiple"

/-- Gives every unversioned text edit to a document whose URI satisfies `isTarget` the version
`version`, after moving `changes?` into `documentChanges?` (see `toDocumentChanges`).

vscode-languageclient does not apply an edit if one of its versions differs from the version of the
document open in the editor. So if `version` is the version of the document whose contents the edit
was computed against, the edit is not applied if the document has changed since. -/
def withVersion (edit : WorkspaceEdit) (isTarget : DocumentUri → Bool) (version : Nat) :
    WorkspaceEdit :=
  let edit := edit.toDocumentChanges
  { edit with
    documentChanges? := edit.documentChanges?.map (·.map fun
      | .edit e =>
        if isTarget e.textDocument.uri && e.textDocument.version?.isNone then
          .edit { e with textDocument := { e.textDocument with version? := some version } }
        else .edit e
      | change => change) }

/-- Whether `edit.documentChanges?` has a text edit to a document without a version.

Lean core's `ToJson` omits the version of such an edit, where LSP requires `"version": null`, and
vscode-languageclient then rejects the whole edit. `toJsonWithNullVersions` works around this where
we serialize the edit ourselves, but not where Lean core does, as for the edit of a code action.

TODO: remove along with `toJsonWithNullVersions`. -/
def hasUnversionedTextEdits (edit : WorkspaceEdit) : Bool :=
  edit.documentChanges?.any (·.any fun
    | .edit e => e.textDocument.version?.isNone
    | _ => false)

end WorkspaceEdit

/-- Serializes `p`, using `WorkspaceEdit.toJsonWithNullVersions` for `p.edit`.

TODO: remove along with `WorkspaceEdit.toJsonWithNullVersions`. -/
def ApplyWorkspaceEditParams.toJsonWithNullVersions (p : ApplyWorkspaceEditParams) : Json :=
  (toJson p).setObjVal! "edit" p.edit.toJsonWithNullVersions

end Lean.Lsp
