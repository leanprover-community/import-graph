/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Widget.LinkDisplay

/-!
# Edit links

`editLink` creates a `MessageData` widget that applies an `Lsp.WorkspaceEdit` when clicked.
Unlike Lean's "Try this" widget, the edit may touch files other than the current one, including
creating new files. `lazyEditLink` is the same, except that the edit is computed when the link is
clicked, by a metaprogram given when the link is made.

## Why the edit goes through the server

The infoview's own `EditorApi.applyEdit` cannot be used for this: in VS Code it silently drops any
edit which is not a text edit to exactly one file open in a visible editor (vscode-lean4 #702), and
it does not report whether the edit was applied. Instead, the widget calls the RPC method
`applyEditViaServer`, which sends a `workspace/applyEdit` request to the editor and returns the
outcome, so that the widget can tell the user what happened.

## What the server can see

The editor applies an edit to its own copy of each file, which includes changes the user has not
saved. Of those copies, the Lean server sees only the current document's, the one the link is in
(see `CurrentDocument`). For every other file, it sees only what is on disk. (Lean's top-level
server process also sees the copies of other open Lean files, but the file worker that answers the
widget cannot ask it for them.) So:

* Edits to the current document are checked against the server's copy of it, and carry its version
  (see `Lsp.WorkspaceEdit.withVersion`), so that the editor refuses them if it has changed by the
  time they arrive.
* Edits to other existing files are computed against what is on disk. Unsaved changes to them would
  put the edit in the wrong place, and nothing can detect that. So by default the user is asked to
  confirm such edits (see `precheck`).
* An edit which applies changes to a file which is not open in the editor may leave them unsaved.
  (vscode-languageclient applies the edit with `workspace.applyEdit`, without marking it as a
  refactoring, and VS Code saves only the files of refactorings.) After an edit is applied,
  `applyEditViaServer` checks which files' contents on disk it did not change, and the widget lists
  them as links which open them.

## Avoiding bad overwrites

* `Lsp.WorkspaceEdit.createFile` creates a file without overwriting it: `applyEditViaServer` does
  not send the edit if the file already exists, even if the user asks to apply the edit anyway, and
  if the file is created in the meantime, the editor refuses the whole edit.
* Unless `checkUpToDate := false`, `editLink` records the state of every file the edit touches when
  the link is made, and asks the user to confirm the edit if any of them has changed by the time the
  link is clicked (see `ExpectedFile`). The record is of the server's copy of the current document,
  and of the copy on disk of every other file, so it cannot see unsaved changes to other files,
  including the changes of the edit itself.
* Once an edit has been applied, clicking its link again asks the user to confirm applying it again.
* While the edit is being computed and checked, the link offers to cancel it. Cancelling is a
  request of its own (see `EditCancellation`), which the server handles at once: the edit is then
  not sent, and a lazy edit's computation is interrupted. The widget keeps waiting for the outcome,
  so that if the edit had already been sent, it learns what the editor did with it. If the
  computation cannot be interrupted, the user may stop waiting instead.
* `Lsp.WorkspaceEdit.requireConfirmation` asks the editor to show the user the edit before applying
  it. (VS Code shows a preview of the change against the editor's copies of the files.)

The user confirms an edit in the widget itself, which shows why the edit needs confirmation next to
links to apply it anyway or cancel it.

VS Code never says why it did not apply an edit, so `applyEditViaServer` guesses the reason from
the edit itself; see `guessNotAppliedReason?`.
-/

open Lean Server

public meta section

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

If the editor does not support change annotations, `applyEditViaServer` refuses to send the edit
instead of applying it without confirmation. -/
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
def nonOverwritingCreates (edit : WorkspaceEdit) : Array DocumentUri :=
  (edit.documentChanges?.getD #[]).filterMap fun
    | .create c => if c.options?.any (fun o => o.overwrite || o.ignoreIfExists) then none else c.uri
    | _ => none

/-- The files which `edit` touches, without duplicates: every file it edits, creates or deletes, and
both the old and new names of every file it renames. -/
def touchedFiles (edit : WorkspaceEdit) : Array DocumentUri :=
  let fromDocumentChanges := (edit.documentChanges?.getD #[]).flatMap fun
    | .edit e => #[e.textDocument.uri]
    | .create c => #[c.uri]
    | .rename r => #[r.oldUri, r.newUri]
    | .delete d => #[d.uri]
  let all := edit.changes?.elim fromDocumentChanges fun changes =>
    changes.foldl (init := fromDocumentChanges) fun acc uri _ => acc.push uri
  all.foldl (init := #[]) fun acc uri => if acc.contains uri then acc else acc.push uri

/-- The files which `edit` creates, with or without overwriting them. -/
def createdFiles (edit : WorkspaceEdit) : Array DocumentUri :=
  (edit.documentChanges?.getD #[]).filterMap fun
    | .create c => some c.uri
    | _ => none

/-- Whether `e` changes nothing: it inserts nothing, and replaces nothing. -/
def _root_.Lean.Lsp.TextEdit.isTrivial (e : TextEdit) : Bool :=
  e.newText.isEmpty && e.range.start == e.range.end

/-- The files whose text `edit` changes, without duplicates: those with a nontrivial text edit. -/
def textEditedFiles (edit : WorkspaceEdit) : Array DocumentUri :=
  let fromDocumentChanges := (edit.documentChanges?.getD #[]).filterMap fun
    | .edit e => if e.edits.all (·.isTrivial) then none else some e.textDocument.uri
    | _ => none
  let all := edit.changes?.elim fromDocumentChanges fun changes =>
    changes.foldl (init := fromDocumentChanges) fun acc uri edits =>
      if edits.all (·.isTrivial) then acc else acc.push uri
  all.foldl (init := #[]) fun acc uri => if acc.contains uri then acc else acc.push uri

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

end WorkspaceEdit

/-- Serializes `p`, using `WorkspaceEdit.toJsonWithNullVersions` for `p.edit`.

TODO: remove along with `WorkspaceEdit.toJsonWithNullVersions`. -/
def ApplyWorkspaceEditParams.toJsonWithNullVersions (p : ApplyWorkspaceEditParams) : Json :=
  (toJson p).setObjVal! "edit" p.edit.toJsonWithNullVersions

end Lean.Lsp


namespace ImportGraph.Widget

/-- The files among `uris` which exist on disk. -/
def existingFiles (uris : Array Lsp.DocumentUri) : IO (Array Lsp.DocumentUri) :=
  uris.filterM fun uri => (System.Uri.fileUriToPath? uri).elim (pure false) (·.pathExists)

/-- The name of the file at `path`, in backticks, for use in messages. -/
def fileDisplayName (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The names of the files `paths`, in backticks and separated by commas, for use in messages. -/
def fileDisplayNames (paths : Array System.FilePath) : String :=
  ", ".intercalate (paths.map fileDisplayName).toList

/-- The reason given for not applying an edit which would create the existing files `uris`. -/
def alreadyExistReason (uris : Array Lsp.DocumentUri) : String :=
  let names := uris.map fun uri =>
    s!"`{(System.Uri.fileUriToPath? uri).bind (·.fileName) |>.getD uri}`"
  s!"{", ".intercalate names.toList} already exist{if names.size == 1 then "s" else ""}."

/-- A hash of `text` which ignores the difference between `\r\n` and `\n` line endings, as the Lean
server's copy of a document does (see `Lean.Server.DocumentMeta.text`). -/
def hashText (text : String) : UInt64 :=
  hash text.crlfToLf

/-- The state of a copy of a file. -/
inductive FileState where
  /-- There is no file. -/
  | absent
  /-- There is a file, and `hash` is the hash of its contents. -/
  | present (hash : UInt64)
  deriving Inhabited, BEq, Repr

namespace FileState

/-- The state of a file whose contents are `text`. -/
def ofText (text : String) : FileState :=
  .present (hashText text)

/-- The current state of the file at `path` on disk.

Contents which are valid UTF-8 are hashed with `hashText`, so that the state can be compared with
the state of the Lean server's copy of a document. Other contents are hashed as bytes. -/
def readDisk (path : System.FilePath) : IO FileState := do
  unless ← path.pathExists do return .absent
  let bytes ← IO.FS.readBinFile path
  return .present <| (String.fromUTF8? bytes).elim bytes.hash hashText

/-- Whether a file in state `after` has the same contents as one in state `before`, or is empty
having been absent. In other words, whether a text edit to the file has not reached it. -/
def unchangedBy (before after : FileState) : Bool :=
  after == before || (before == .absent && after == .ofText "")

/-- Encodes `.absent` as `"absent"` and `.present hash` as `{"present": "<hash>"}`, with `hash` in
decimal. The hash is a string because JavaScript, through which the widget passes it, cannot
represent every `UInt64` as a number. -/
instance : ToJson FileState where
  toJson
    | .absent => "absent"
    | .present hash => Json.mkObj [("present", toString hash)]

instance : FromJson FileState where
  fromJson? json := do
    if json == "absent" then return .absent
    let hash ← json.getObjValAs? String "present"
    let some hash := hash.toNat?.filter (· < UInt64.size)
      | throw s!"expected a `UInt64` in decimal, got {hash}"
    return .present hash.toUInt64

end FileState

/-- The document a link is in, as the Lean server sees it. -/
structure CurrentDocument where
  /-- The path of the document. -/
  path : System.FilePath
  /-- The text of the document, including changes which have not been saved in the editor. -/
  text : String
  deriving Inhabited, Repr

namespace CurrentDocument

/-- The document being elaborated. -/
def get : CoreM CurrentDocument :=
  return { path := ← getFileName, text := (← getFileMap).source }

/-- The document `doc`, as `Lean.Server.DocumentMeta.mkInputContext` names it. -/
def ofMeta (doc : DocumentMeta) : CurrentDocument where
  path := (System.Uri.fileUriToPath? doc.uri).getD doc.uri
  text := doc.text.source

/-- Whether `path` is the path of `doc`. -/
def isAtPath (doc : CurrentDocument) (path : System.FilePath) : Bool :=
  doc.path.normalize == path.normalize

/-- Whether `uri` is the URI of `doc`. -/
def isAt (doc : CurrentDocument) (uri : Lsp.DocumentUri) : Bool :=
  (System.Uri.fileUriToPath? uri).any doc.isAtPath

end CurrentDocument

/-- Where a copy of a file's contents was read from. -/
inductive CopySource where
  /-- The Lean server's copy of the document the link is in (see `CurrentDocument`), which includes
  changes not yet saved in the editor. -/
  | editor
  /-- The file on disk. -/
  | disk
  deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- The copy of the file at `path` which can be seen from `doc`: the server's copy if it is `doc`,
and the file on disk otherwise. -/
def readCopy (doc : CurrentDocument) (path : System.FilePath) : IO (CopySource × FileState) := do
  if doc.isAtPath path then return (.editor, .ofText doc.text)
  return (.disk, ← FileState.readDisk path)

/-- A file which an edit expects to be in the state `state` when it is applied, because it was in
that state when the edit was made. -/
structure ExpectedFile where
  /-- The path of the file. -/
  path : System.FilePath
  /-- Where the copy of the file was read from when the edit was made. -/
  source : CopySource
  /-- The state of that copy. -/
  state : FileState
  deriving Inhabited, BEq, Repr

namespace ExpectedFile

instance : ToJson ExpectedFile where
  toJson e :=
    Json.mkObj [("path", e.path.toString), ("source", toJson e.source), ("state", toJson e.state)]

instance : FromJson ExpectedFile where
  fromJson? json := return {
    path := ← json.getObjValAs? String "path"
    source := ← json.getObjValAs? CopySource "source"
    state := ← json.getObjValAs? FileState "state" }

/-- The current state of every file that `edit` touches (see `Lsp.WorkspaceEdit.touchedFiles`),
read with `readCopy doc`, except for those whose URIs are not `file://` URIs. -/
def current (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : IO (Array ExpectedFile) :=
  edit.touchedFiles.filterMapM fun uri => do
    let some path := System.Uri.fileUriToPath? uri | return none
    let (source, state) ← readCopy doc path
    return some { path, source, state }

/-- If the file is no longer in the expected state, as read with `readCopy doc`, a description of
the change.

The copy read now may come from a different source than the copy read when the edit was made:
whether a file is the current document can differ between the two. Their states can still be
compared, since both hash the contents in the same way (see `FileState.readDisk`), so the file is
unchanged if the two copies have the same contents. -/
def changedReason? (doc : CurrentDocument) (e : ExpectedFile) : IO (Option String) := do
  let (source, now) ← readCopy doc e.path
  if now == e.state then return none
  let what := match e.state, now with
    | .absent, _ => "has been created"
    | _, .absent => "has been deleted"
    | _, _ => "has changed"
  let where_ := match e.source, source with
    | .editor, .editor => " in the editor"
    | .disk, .disk => " on disk"
    | .disk, .editor => " (comparing the editor's copy now with the copy on disk then)"
    | .editor, .disk => " (comparing the copy on disk now with the editor's copy then)"
  return some s!"{fileDisplayName e.path} {what}{where_} since this link was made."

end ExpectedFile

/-- The files other than `doc` whose existing text `edit` changes: those it makes text edits to
without creating them. Neither the server nor the widget can see unsaved changes to them in the
editor. -/
def unseenFiles (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : Array System.FilePath :=
  let created := edit.createdFiles
  edit.textEditedFiles.filterMap fun uri => do
    guard !created.contains uri
    let path ← System.Uri.fileUriToPath? uri
    guard !doc.isAtPath path
    return path

/-- What happens to an edit before it is sent to the editor. -/
inductive Precheck where
  /-- The edit is sent. -/
  | send
  /-- The edit cannot be sent, because of `reason`. -/
  | refuse (reason : String)
  /-- The edit is sent only if the user confirms it, because of `reason`. -/
  | confirm (reason : String)
  deriving Inhabited, BEq, Repr

/-- Decides whether to send `edit` to an editor with capabilities `caps`, from the document `doc`.

The edit is refused if the editor cannot apply it as intended, or if it would create a file without
overwriting it which already exists. Otherwise, unless `force` is true, the user is asked to confirm
it if

* a file in `expected` which the edit touches is no longer in its expected state, or
* `confirmUnseen` is true and the edit changes the existing text of files other than `doc` (see
  `unseenFiles`). -/
def precheck (caps : Lsp.ClientCapabilities) (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit)
    (expected : Array ExpectedFile) (confirmUnseen force : Bool) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .refuse reason
  let existing ← existingFiles edit.nonOverwritingCreates
  unless existing.isEmpty do return .refuse (alreadyExistReason existing)
  if force then return .send
  let touched := edit.touchedFiles.filterMap System.Uri.fileUriToPath?
  let mut concerns := #[]
  for e in expected do
    if touched.any (·.normalize == e.path.normalize) then
      if let some reason ← e.changedReason? doc then
        concerns := concerns.push reason
  let unseen := unseenFiles doc edit
  if confirmUnseen && !unseen.isEmpty then
    concerns := concerns.push s!"Unsaved changes to {fileDisplayNames unseen} in the editor \
      cannot be seen from here, and would put this edit in the wrong place."
  return if concerns.isEmpty then .send else .confirm (" ".intercalate concerns.toList)

/-- The files other than `doc` whose text `edit` changes, with their current states on disk. -/
def textEditedFilesOnDisk (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) :
    IO (Array (System.FilePath × FileState)) :=
  edit.textEditedFiles.filterMapM fun uri => do
    let some path := System.Uri.fileUriToPath? uri | return none
    if doc.isAtPath path then return none
    return some (path, ← FileState.readDisk path)

/-- Of the files `before`, with their states on disk before an edit which changes their text was
applied, those whose contents on disk the edit has not changed: its changes to them are in the
editor, but not yet saved. -/
def unsavedFiles (before : Array (System.FilePath × FileState)) : IO (Array System.FilePath) :=
  before.filterMapM fun (path, state) => do
    return if state.unchangedBy (← FileState.readDisk path) then some path else none

/-- Guesses why the editor did not apply `edit`, sent from the document `doc`, for when the editor
does not say. (VS Code never does.) Returns `none` if there is no good guess.

* If a file which `edit` creates without overwriting now exists, the editor refused to create it.
* Otherwise, if `edit` needs confirmation, the user cancelled it.
* Otherwise, if `edit` changes the text of `doc`, then `doc` changed in the editor while the edit
  was being sent, so that the edit's version of it (see `Lsp.WorkspaceEdit.withVersion`) was out of
  date. -/
def guessNotAppliedReason? (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) :
    IO (Option String) := do
  let existing ← existingFiles edit.nonOverwritingCreates
  if !existing.isEmpty then return alreadyExistReason existing
  if edit.needsConfirmation then return "The edit was cancelled."
  if edit.textEditedFiles.any doc.isAt then
    return s!"{fileDisplayName doc.path} changed in the editor while the edit was being applied."
  return none

/-- An edit which is computed when its link is clicked. -/
structure LazyEdit where
  /-- Computes the edit, or returns why it could not. The computation is interrupted (and returns
  an error) once `cancelTk` is set, wherever it checks for interruption (e.g. `Core.checkSystem`,
  which most of Lean's metaprograms call regularly). -/
  compute (cancelTk : IO.CancelToken) : IO (Except String Lsp.WorkspaceEdit)
  deriving TypeName

/-- An edit computed by running `mkEdit` when its link is clicked, in the context in which
`ofCoreM` itself is run: with the same environment, options and file map, for instance. Only the
edit is kept: messages which `mkEdit` logs are discarded.

As in `Core.wrapAsync`, `mkEdit` gets its own name generators, so that the names it generates do not
clash with those generated after `ofCoreM`. It is cancelled by the token given to `compute`, not by
the cancellation of the elaboration it was made in, and its heartbeats are counted from when it
starts. -/
def LazyEdit.ofCoreM (mkEdit : CoreM Lsp.WorkspaceEdit) : CoreM LazyEdit := do
  let (childNGen, parentNGen) := (← getNGen).mkChild
  setNGen parentNGen
  let (childDeclNGen, parentDeclNGen) := (← getDeclNGen).mkChild
  setDeclNGen parentDeclNGen
  let st := { (← get) with ngen := childNGen, auxDeclNGen := childDeclNGen }
  let ctx ← read
  return { compute := fun cancelTk => do
    let ctx := { ctx with cancelTk? := some cancelTk, initHeartbeats := ← IO.getNumHeartbeats }
    match ← (mkEdit.run ctx st).toBaseIO with
    | .ok (edit, _) => return .ok edit
    | .error e => return .error (← e.toMessageData.toString) }

/-- Lets an edit link cancel applying its edit (with `cancelEditViaServer`) while
`applyEditViaServer` is applying it. Each link has its own.

Cancelling is a request of its own, not an LSP `$/cancelRequest` of the call to
`applyEditViaServer`: the Lean server answers a request cancelled that way with an error, whatever
its handler returns, and the widget could not learn whether the edit was applied after all.

Prior art: ProofWidgets' `server_rpc_method_cancellable` (`ProofWidgets/Cancellable.lean`) also
cancels with a request of its own. We follow it in that, but diverge where an edit, unlike the HTML
ProofWidgets computes, has effects:

* After cancelling, the widget keeps waiting for the call's outcome, since the edit may already have
  been sent to the editor. ProofWidgets forgets a cancelled call, and its outcome with it.
* The call is cancelled through a cancel token which `LazyEdit.compute` passes to `CoreM`, so that
  `Core.checkSystem` notices it. ProofWidgets cancels the call's task with `IO.cancel`, which only
  `IO.checkCanceled` notices.
* The widget waits for the response to the call itself, rather than polling for it, and the
  cancellation is kept per link, in the widget's RPC session, rather than in a global registry. -/
structure EditCancellation where
  /-- The number of the latest call to `applyEditViaServer` that either it or
  `cancelEditViaServer` has seen, with the cancel token of that call. -/
  latest : IO.Ref (Nat × IO.CancelToken)
  deriving TypeName

namespace EditCancellation

/-- A cancellation for a new edit link. -/
def new : BaseIO EditCancellation := do
  return { latest := ← IO.mkRef (0, ← IO.CancelToken.new) }

/-- The cancel token of call number `call`. The calls of a link are numbered by the widget in
increasing order, but `applyEditViaServer` and `cancelEditViaServer` may see a call's number in
either order, so whichever sees it first makes its token. A call older than the latest gets a token
of its own, which nothing sets. -/
def token (c : EditCancellation) (call : Nat) : BaseIO IO.CancelToken := do
  let (latest, tk) ← c.latest.get
  if call == latest then return tk
  let tk ← IO.CancelToken.new
  if call > latest then c.latest.set (call, tk)
  return tk

end EditCancellation

/-- Where the edit of an edit link comes from. -/
inductive EditSource where
  /-- The edit was computed when the link was made. -/
  | eager (edit : Lsp.WorkspaceEdit)
  /-- The edit is computed when the link is clicked. -/
  | lazy (edit : WithRpcRef LazyEdit)
  deriving RpcEncodable

/-- The parameters of `applyEditViaServer`. -/
structure ApplyEditParams where
  /-- The edit. -/
  source : EditSource
  /-- A label for the edit in the editor's undo stack. -/
  label? : Option String := none
  /-- The files which the edit expects to find unchanged (see `precheck`). -/
  expected : Array ExpectedFile := #[]
  /-- Whether to ask for confirmation of edits to the existing text of files other than the current
  document (see `precheck`). -/
  confirmUnseen : Bool := true
  /-- Whether to send the edit without asking for confirmation (see `precheck`). The widget sets
  this once the user has confirmed the edit. -/
  force : Bool := false
  /-- How the widget cancels applying the edit. -/
  cancellation : WithRpcRef EditCancellation
  /-- The number of this call to `applyEditViaServer` among the link's calls, for cancelling it.
  The widget sets this. -/
  call : Nat := 0
  deriving RpcEncodable

/-- What became of an edit which the user asked to apply. -/
inductive ApplyEditOutcome where
  /-- The editor applied the edit. Its changes to the files `unsaved` are in the editor, but not
  yet saved. -/
  | applied (unsaved : Array Lsp.DocumentUri)
  /-- The edit was not applied, for the reason `reason?`, if it is known. -/
  | notApplied (reason? : Option String)
  /-- The edit was not sent to the editor, since it needs confirmation by the user, because of
  `reason`. -/
  | unconfirmed (reason : String)
  /-- The edit was not sent to the editor, since the user cancelled it first. -/
  | cancelled
  deriving Inhabited, BEq, Repr

/-- Encodes the outcome as an object whose `kind` is the name of its constructor, with the
constructor's arguments as further fields. -/
instance : ToJson ApplyEditOutcome where
  toJson
    | .applied unsaved => Json.mkObj [("kind", "applied"), ("unsaved", toJson unsaved)]
    | .notApplied reason? => Json.mkObj <|
        ("kind", "notApplied") :: reason?.toList.map (("reason", toJson ·))
    | .unconfirmed reason => Json.mkObj [("kind", "unconfirmed"), ("reason", reason)]
    | .cancelled => Json.mkObj [("kind", "cancelled")]

instance : FromJson ApplyEditOutcome where
  fromJson? json := do
    match ← json.getObjValAs? String "kind" with
    | "applied" => return .applied (← json.getObjValAs? (Array Lsp.DocumentUri) "unsaved")
    | "notApplied" => return .notApplied (json.getObjValAs? String "reason").toOption
    | "unconfirmed" => return .unconfirmed (← json.getObjValAs? String "reason")
    | "cancelled" => return .cancelled
    | kind => throw s!"unknown kind of outcome: {kind}"

/-- Checks `edit` with `precheck`, and if it passes, asks the editor to apply it by sending it a
`workspace/applyEdit` request.

Edits to the text of the current document are given its current version (see
`Lsp.WorkspaceEdit.withVersion`), so that they are not applied if it has changed since. If the
editor applies the edit, reports which files it changed the text of without saving them (see
`unsavedFiles`). If it does not, and gives no reason, guesses the reason with
`guessNotAppliedReason?`.

If `cancelTk` is set before the edit is sent, it is not sent. -/
def applyChecked (edit : Lsp.WorkspaceEdit) (p : ApplyEditParams) (cancelTk : IO.CancelToken) :
    RequestM (RequestTask ApplyEditOutcome) := do
  let docMeta := (← RequestM.readDoc).meta
  let doc := CurrentDocument.ofMeta docMeta
  let caps := (← read).initParams.capabilities
  match ← precheck caps doc edit p.expected p.confirmUnseen p.force with
  | .refuse reason => return ServerTask.pure <| .ok (.notApplied reason)
  | .confirm reason => return ServerTask.pure <| .ok (.unconfirmed reason)
  | .send =>
  if ← cancelTk.isSet then return ServerTask.pure <| .ok .cancelled
  let edit := edit.withVersion doc.isAt docMeta.version
  let before ← textEditedFilesOnDisk doc edit
  let params : Lsp.ApplyWorkspaceEditParams := { label? := p.label?, edit }
  let response ← RequestM.sendServerRequest Json Lsp.ApplyWorkspaceEditResult
    "workspace/applyEdit" params.toJsonWithNullVersions
  RequestM.mapTaskCheap response fun
    | .success result => do
      if result.applied then
        return .applied <| (← unsavedFiles before).map System.Uri.pathToUri
      return .notApplied (result.failureReason? <|> (← guessNotAppliedReason? doc edit))
    | .failure _ msg => return .notApplied s!"The editor reported an error: {msg}"

/-- Applies the edit of an edit link, computing it first if it is lazy, with `applyChecked`.

Until the edit is sent to the editor, `cancelEditViaServer` can cancel this call: then the edit is
not sent, a lazy edit's computation is interrupted (see `LazyEdit.compute`), and the outcome is
`.cancelled`. Once the edit has been sent, the call cannot be cancelled, and its outcome is what the
editor did. Either way, the widget learns what happened. -/
@[server_rpc_method]
public def applyEditViaServer (p : ApplyEditParams) : RequestM (RequestTask ApplyEditOutcome) := do
  let cancelTk ← p.cancellation.val.token p.call
  if ← cancelTk.isSet then return ServerTask.pure <| .ok .cancelled
  match p.source with
  | .eager edit => applyChecked edit p cancelTk
  | .lazy lazy =>
    let computed ← RequestM.asTask (lazy.val.compute cancelTk : IO _)
    RequestM.bindRequestTaskCheap computed fun result => do
      if ← cancelTk.isSet then return ServerTask.pure <| .ok .cancelled
      match result with
      | .ok edit => applyChecked edit p cancelTk
      | .error msg =>
        return ServerTask.pure <| .ok (.notApplied s!"Could not compute the edit: {msg}")

/-- The parameters of `cancelEditViaServer`. -/
structure CancelEditParams where
  /-- The cancellation of the edit link. -/
  cancellation : WithRpcRef EditCancellation
  /-- The number of the call to `applyEditViaServer` to cancel. -/
  call : Nat
  deriving RpcEncodable

/-- Cancels the call number `p.call` to `applyEditViaServer` of an edit link, whether or not that
call has started. Returns at once; the call itself returns `.cancelled` if it had not yet sent the
edit to the editor. -/
@[server_rpc_method]
public def cancelEditViaServer (p : CancelEditParams) : RequestM (RequestTask Bool) := do
  (← p.cancellation.val.token p.call).set
  return ServerTask.pure <| .ok true

/--
Props for the edit link widget.

* `params`: the edit and how to check it, for `applyEditViaServer`.
* `display`: how the link is displayed.
* `icon`: the codicon shown while idle.
* `hoverText`: the text shown on hover while idle.
* `notAppliedHint?`: shown if the editor does not apply the edit, and neither the editor nor
  `applyEditViaServer` can say why.
* `reveal?`: if present, a location to show in the editor once the edit has been applied.
-/
structure EditLinkProps where
  params : ApplyEditParams
  display : LinkDisplay
  icon : String
  hoverText : String
  notAppliedHint? : Option String := none
  reveal? : Option Lsp.Location := none
  deriving Server.RpcEncodable

/-- The edit link widget. Renders `display` as a link which applies an edit via
`applyEditViaServer`, following the conventions in `ImportGraph.Widget.LinkDisplay`. After the link,
it shows

* while the edit is being applied, a link to cancel it, and while cancelling, a link to stop
  waiting for the outcome;
* why the edit needs confirmation, with links to apply it anyway or cancel it;
* why the edit was not applied, if it was not; or
* which files the edit changed without saving them, as links which open them. -/
@[widget_module]
def EditLink : Widget.Module where javascript := r#"
import * as React from 'react'
import { EditorContext, useRpcSession } from '@leanprover/infoview'
const h = React.createElement

const defaultHint = 'The editor did not apply the edit, and did not say why.'
const warn = 'var(--vscode-editorWarning-foreground)'
const err = 'var(--vscode-errorForeground)'

const fileName = uri => decodeURIComponent(uri.slice(uri.lastIndexOf('/') + 1))

export default function ({ params, display, icon, hoverText, notAppliedHint, reveal }) {
  const states = {
    idle:        { iconName: icon, title: hoverText },
    pending:     { iconName: 'loading codicon-modifier-spin', title: 'Applying edit...' },
    cancelling:  { iconName: 'loading codicon-modifier-spin', title: 'Cancelling...' },
    applied:     { iconName: 'check', title: 'Edit applied' },
    unconfirmed: { iconName: 'question', title: 'Apply this edit anyway?', color: warn },
    notApplied:  { iconName: 'warning', title: 'Edit not applied; click to try again',
      color: warn },
    error:       { iconName: 'error', title: 'Could not apply the edit; click to try again',
      color: err },
  }
  const ec = React.useContext(EditorContext)
  const rs = useRpcSession()
  const [status, setStatus] = React.useState('idle')
  // Whether the edit has been applied at least once, so that cancelling returns to 'applied'.
  const everApplied = React.useRef(false)
  const settled = () => everApplied.current ? 'applied' : 'idle'
  // The number of the latest call to `applyEditViaServer`. The outcomes of earlier calls, which
  // the user stopped waiting for, are ignored.
  const call = React.useRef(0)
  // Why the edit needs confirmation ('unconfirmed') or was not applied ('notApplied', 'error').
  const [message, setMessage] = React.useState('')
  // The URIs of the files the edit changed without saving them ('applied').
  const [unsaved, setUnsaved] = React.useState([])

  const apply = async force => {
    const n = ++call.current
    setStatus('pending')
    let outcome
    try {
      outcome = await rs.call('ImportGraph.Widget.applyEditViaServer',
        { ...params, force, call: n })
    } catch (e) {
      if (n !== call.current) return
      console.warn('Lean widget ImportGraph.Widget.editLink failed:', e)
      setStatus('error')
      setMessage('Could not apply the edit; see the developer console.')
      return
    }
    if (n !== call.current) return
    if (outcome.kind === 'applied') {
      setStatus('applied')
      everApplied.current = true
      setUnsaved(outcome.unsaved)
      if (reveal) {
        const { line, character } = reveal.range.start
        await ec.revealPosition({ uri: reveal.uri, line, character })
      }
    } else if (outcome.kind === 'unconfirmed') {
      setStatus('unconfirmed')
      setMessage(outcome.reason)
    } else if (outcome.kind === 'cancelled') {
      setStatus(settled())
    } else {
      setStatus('notApplied')
      setMessage(outcome.reason ?? notAppliedHint ?? defaultHint)
    }
  }

  // Asks the server to cancel the latest call, and keeps waiting for its outcome: if the edit had
  // already been sent to the editor, the outcome says what the editor did with it.
  const cancel = () => {
    setStatus('cancelling')
    rs.call('ImportGraph.Widget.cancelEditViaServer',
        { cancellation: params.cancellation, call: call.current })
      .catch(e => console.warn('Lean widget ImportGraph.Widget.editLink failed to cancel:', e))
  }

  // Stops waiting for the latest call, e.g. if it is computing an edit which cannot be interrupted.
  const stopWaiting = () => {
    call.current++
    setStatus(settled())
  }

  // The link stays clickable once applied, but applying the edit again needs confirmation: the
  // server cannot see whether the edit's changes are still in the editor.
  const onClick = () => {
    if (status === 'applied') {
      setStatus('unconfirmed')
      setMessage('This edit has already been applied.')
    } else void apply(false)
  }

  const { iconName, title, color } = states[status]
  const iconClass = 'font-codicon codicon codicon-' + iconName
  const style = color ? { color } : undefined
  // While pending or cancelling, the link cannot be clicked.
  const busy = status === 'pending' || status === 'cancelling'
  const [tag, linkProps] = busy
    ? ['span', { title, style, className: '' }]
    : ['a', { onClick, title, style, className: 'link pointer dim ' }]

  // Icon-only: the codicon is the link. Otherwise, the link text is preceded by the codicon if
  // asked for, or if there is a status to show.
  const showIcon = display === 'iconOnly' || display.hasIcon || status !== 'idle'
  const link = display === 'iconOnly'
    ? h(tag, { ...linkProps, className: linkProps.className + iconClass })
    : h(tag, linkProps,
        showIcon && h('span', { className: iconClass }), showIcon && ' ', display.text)

  const action = (text, title, onClick) =>
    h('a', { onClick, title, className: 'link pointer dim' }, text)
  const after = []
  if (status === 'unconfirmed') {
    after.push(' ', message, ' ',
      action('[apply anyway]', 'Apply the edit anyway', () => void apply(true)), ' ',
      action('[cancel]', 'Do not apply the edit', () => setStatus(settled())))
  } else if (status === 'pending') {
    after.push(' ', action('[cancel]',
      'Cancel the edit, unless it has already been sent to the editor', cancel))
  } else if (status === 'cancelling') {
    after.push(' Cancelling... ', action('[stop waiting]',
      'Stop waiting to learn whether the edit was applied; it may still be applied', stopWaiting))
  } else if (status === 'notApplied' || status === 'error') {
    after.push(' ', message)
  } else if (status === 'applied' && unsaved.length > 0) {
    after.push(' Not yet saved: ')
    unsaved.forEach((uri, i) => {
      if (i > 0) after.push(', ')
      after.push(action(h('code', {}, fileName(uri)), 'Open ' + fileName(uri),
        () => void ec.revealPosition({ uri, line: 0, character: 0 })))
    })
  }
  return h('span', {}, link, after.length > 0 && h('span', { style }, ...after))
}
"#

/-- Builds the edit link widget for `params`; see `editLink`. -/
def mkEditLink (params : ApplyEditParams) (display : LinkDisplay) (icon hoverText : String)
    (notAppliedHint? : Option String) (reveal? : Option Lsp.Location) : CoreM MessageData := do
  let props : EditLinkProps := { params, display, icon, hoverText, notAppliedHint?, reveal? }
  return .ofWidget
    (← Widget.WidgetInstance.ofHash EditLink.javascriptHash <|
      Server.RpcEncodable.rpcEncode props)
    m!"[click-to-edit]{if let some text := display.text? then m!" {text}" else m!""}"

/-- Builds a `MessageData` widget which applies `edit` when clicked, and then shows whether the
editor applied it.

* `display` is how the link is displayed (see `LinkDisplay`). A `String` is displayed as text
  preceded by the codicon.
* `icon` is the codicon shown while idle: by default, `edit`. It turns into a check once the edit
  has been applied.
* `hoverText` is the text shown on hover while idle: by default, "Apply edit".
* `label?` labels the edit in the editor's undo stack.
* `notAppliedHint?` is shown if the editor does not apply the edit, and neither the editor nor
  `applyEditViaServer` can say why (see `guessNotAppliedReason?`).
* `reveal?` is a location to show in the editor once the edit has been applied.
* If `checkUpToDate` is true (the default), the state of every file the edit touches is recorded
  now, and the user is asked to confirm the edit if any of them has changed by the time the link is
  clicked. For the current document, this is the Lean server's copy, which includes unsaved changes;
  for other files, it is the file on disk (see `readCopy`).
* If `confirmUnseen` is true (the default), the user is asked to confirm the edit if it changes the
  existing text of files other than the current document, whose unsaved changes cannot be seen
  (see `unseenFiles`).

See `Lsp.WorkspaceEdit.createFile`, `Lsp.WorkspaceEdit.insertText` and
`Lsp.WorkspaceEdit.requireConfirmation` for constructing edits, and `lazyEditLink` for computing the
edit when the link is clicked. -/
def editLink (edit : Lsp.WorkspaceEdit) (display : LinkDisplay) (icon := "edit")
    (hoverText := "Apply edit") (label? : Option String := none)
    (notAppliedHint? : Option String := none) (reveal? : Option Lsp.Location := none)
    (checkUpToDate := true) (confirmUnseen := true) : CoreM MessageData := do
  let expected ←
    if checkUpToDate then ExpectedFile.current (← CurrentDocument.get) edit else pure #[]
  let cancellation ← WithRpcRef.mk (← EditCancellation.new)
  mkEditLink { source := .eager edit, label?, expected, confirmUnseen, cancellation } display icon
    hoverText notAppliedHint? reveal?

/-- Like `editLink`, but computes the edit by running `mkEdit` when the link is clicked, in the
context in which `lazyEditLink` is run (see `LazyEdit.ofCoreM`). If `mkEdit` throws, the edit is not
applied, and the error is shown.

The edit is computed from the files as they are on disk when the link is clicked, and so needs no
check that they are up to date. The current document is the exception: `mkEdit` sees it as it was
when the link was made (e.g. through `getFileMap`). So if `checkUpToDate` is true (the default), the
user is asked to confirm an edit to the current document if it has changed since then. -/
def lazyEditLink (mkEdit : CoreM Lsp.WorkspaceEdit) (display : LinkDisplay) (icon := "edit")
    (hoverText := "Apply edit") (label? : Option String := none)
    (notAppliedHint? : Option String := none) (reveal? : Option Lsp.Location := none)
    (checkUpToDate := true) (confirmUnseen := true) : CoreM MessageData := do
  let doc ← CurrentDocument.get
  let expected := if checkUpToDate then
    #[{ path := doc.path, source := .editor, state := .ofText doc.text }] else #[]
  let lazy ← WithRpcRef.mk (← LazyEdit.ofCoreM mkEdit)
  let cancellation ← WithRpcRef.mk (← EditCancellation.new)
  mkEditLink { source := .lazy lazy, label?, expected, confirmUnseen, cancellation } display icon
    hoverText notAppliedHint? reveal?

end ImportGraph.Widget
