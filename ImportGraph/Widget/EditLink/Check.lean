/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Lsp.WorkspaceEdit
public import Lean.Server.Utils

/-!
# Checking edit links' edits against the files they touch

## What the server can see

The editor applies an edit to its own copy of each file, which includes changes the user has not
saved. Of those copies, the Lean server sees only the current document's, the one the link is in.
For every other file, it sees only what is on disk. (Lean's top-level server process also sees the
copies of other open Lean files, but the file worker that answers the widget cannot ask it for
them.) So the current document and the other files an edit touches are checked differently:

* The current document is checked by its text: the text the edit was computed against, kept when
  the link was made (see `Baseline`), against the server's copy when the link is clicked. Edits to
  it also carry its version, so that the editor refuses them if it has changed by the time they
  arrive (see `Lean.Lsp.WorkspaceEdit.withVersion`).
* Other files are checked on disk. Unsaved changes to them would put an edit in the wrong place, and
  nothing can detect that. So by default the user is asked to confirm edits to their existing text
  (see `precheck`).
* An edit to a file which is not open in the editor may leave its changes unsaved.
  (vscode-languageclient applies the edit with `workspace.applyEdit`, without marking it as a
  refactoring, and VS Code saves only the files of refactorings.) Comparing snapshots of the other
  files on disk from before and after the edit shows which (see `FileSnapshot.unchangedFiles`). The
  current document is open in the editor, so its changes are where the user sees them.

Which of the files an edit touches is the current document is decided when the link is clicked,
by comparing their URIs with the document's (see `isDocumentUri`), and nowhere else.

## Checks before sending an edit

`precheck` refuses an edit which the editor cannot apply as intended, or which would create a file
which already exists. Otherwise, it asks the user to confirm an edit if the part of a file which it
depends on has changed since the link was made (see `Baseline`), or if it changes the existing text
of files other than the current document.

What an edit depends on in a file (see `EditDependence` and `editDependencies`) is the whole file
if the edit creates, renames or deletes it. If the edit only changes its text, it is the text before
the end of its last change: the edit's positions count lines and characters from the start, so
nothing after that matters. In particular, an edit made by a command whose elaboration is reused
after a later part of the document changes still passes, since the text up to that command has not
changed. The edit's caller can add to this, e.g. the declaration below an insertion (see
`CheckableWorkspaceEdit`).

## Paths

Paths of files are normalized with `System.FilePath.normalize` where they enter, from a URI (see
`filePath?`), and are compared with `==` everywhere else.

`System.FilePath.normalize` only makes the drive letter and the path separators uniform, on Windows.
It does not resolve `.` or `..` segments or symbolic links, so two paths to the same file can still
differ. That does not happen between the URIs the editor sends and the paths the server derives
from them, which spell a document's path the same way. It can happen for an edit whose URI a
metaprogram built from another spelling of a path to the same file, e.g. through a symbolic link.
If that file is the current document, the edit's changes to it are treated as changes to another
file: they are checked on disk, the user is asked to confirm them, and they do not carry the
document's version.
-/

open Lean Server

public section

namespace ImportGraph.Widget

/-- The path of the `file://` URI `uri`, if it is one, normalized (see "Paths" in the module
documentation). -/
def filePath? (uri : Lsp.DocumentUri) : Option System.FilePath :=
  (System.Uri.fileUriToPath? uri).map (·.normalize)

/-- The paths of the `file://` URIs among `uris`, normalized (see `filePath?`). -/
def filePaths (uris : Std.TreeSet Lsp.DocumentUri) : Array System.FilePath :=
  uris.foldl (init := #[]) fun paths uri => (filePath? uri).elim paths paths.push

/-- Whether the file at `path` is the document `doc`: whether the URI of `doc` is a `file://` URI of
`path`. -/
def isDocumentPath (doc : DocumentMeta) (path : System.FilePath) : Bool :=
  filePath? doc.uri == some path

/-- Whether `uri` names the document `doc`: whether it is a `file://` URI of the file of `doc` (see
`isDocumentPath`), or otherwise is the URI of `doc` itself, as for an unsaved, untitled document.

This is where the files an edit touches are told apart from the current document. -/
def isDocumentUri (doc : DocumentMeta) (uri : Lsp.DocumentUri) : Bool :=
  match filePath? uri with
  | some path => isDocumentPath doc path
  | none => uri == doc.uri

/-- The name of the file at `path`, in backticks, for use in messages. -/
def fileDisplayName (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The name of the document `doc`, in backticks, for use in messages: the name of its file, or its
URI if it is not a `file://` URI. -/
def documentDisplayName (doc : DocumentMeta) : String :=
  (filePath? doc.uri).elim s!"`{doc.uri}`" fileDisplayName

/-- What an edit depends on in a file: if it changes, the edit may no longer do what it was meant
to. Ordered by inclusion, so that `max` gives what two edits depend on together. -/
inductive EditDependence where
  /-- All of the file, e.g. because the edit creates, renames or deletes it. -/
  | whole
  /-- The text before the position `pos`, and whether the file exists. In particular,
  `upTo ⟨0, 0⟩` is only whether the file exists. -/
  | upTo (pos : Lsp.Position)
  deriving Inhabited, BEq, Repr

namespace EditDependence

instance : Max EditDependence where
  max
    | .upTo pos, .upTo pos' => .upTo (if compare pos pos' == .lt then pos' else pos)
    | _, _ => .whole

/-- The text in `text` which `dependence` is on.

A position is converted with `FileMap.lspPosToUtf8Pos`, which reads only the text before it, so the
texts which agree before a position give the same slice. A character past the end of its line runs
on into the following lines, which only makes the slice longer; past the end of the text, the slice
is the whole text. -/
def slice (dependence : EditDependence) (text : FileMap) : String.Slice :=
  match dependence with
  | .whole => text.source.toSlice
  | .upTo pos =>
    text.source.sliceTo ((text.source.pos? (text.lspPosToUtf8Pos pos)).getD text.source.endPos)

/-- Where a change in what `dependence` is on is, to follow "has changed" in messages. -/
def changeLocation : EditDependence → String
  | .whole => ""
  | .upTo ⟨line, 0⟩ => s!" above line {line + 1}"
  | .upTo ⟨line, _⟩ => s!" at or above line {line + 1}"

end EditDependence

/-- The state of a file on disk. -/
inductive FileState where
  /-- There is no file. -/
  | absent
  /-- There is a file, and `hash` is the hash of the part of its contents in question. -/
  | present (hash : UInt64)
  deriving Inhabited, BEq, Repr

namespace FileState

/-- The state of what `dependence` is on in a file whose text is `text`. -/
def ofText (text : FileMap) (dependence : EditDependence := .whole) : FileState :=
  .present (hash (dependence.slice text))

/-- The current state of what `dependence` is on in the file at `path` on disk.

Contents which are valid UTF-8 are read with `\r\n` line endings as `\n`, as the Lean server reads a
document (see `Lean.Server.DocumentMeta.text`): line endings do not change where an edit's
positions point. Other contents are hashed whole, as bytes. -/
def readDisk (path : System.FilePath) (dependence : EditDependence := .whole) : IO FileState := do
  unless ← path.pathExists do return .absent
  let bytes ← IO.FS.readBinFile path
  let some text := String.fromUTF8? bytes | return .present bytes.hash
  return ofText (FileMap.ofString text.crlfToLf) dependence

/-- Whether a file in state `after` has the same contents as one in state `before`, or is empty
having been absent. In other words, whether a text edit to the file has not reached it. -/
def unchangedBy (before after : FileState) : Bool :=
  after == before || (before == .absent && after == ofText (FileMap.ofString ""))

end FileState

/-- The state on disk of what a dependence is on in a file, at some moment. -/
structure FileRecord where
  /-- The path of the file, normalized (see "Paths" in the module documentation). -/
  path : System.FilePath
  /-- What is recorded of the file. -/
  dependence : EditDependence
  /-- Its state. -/
  state : FileState
  deriving Inhabited, BEq, Repr

/-- The states on disk of what dependences are on in some files, at some moment. -/
structure FileSnapshot where
  /-- The parts of the files, with their states. -/
  records : Array FileRecord := #[]
  deriving Inhabited, BEq, Repr

namespace FileSnapshot

/-- The states on disk now of what `dependences` are on, in the files given by their URIs. Files
without `file://` URIs are left out. -/
def take (dependences : Std.TreeMap Lsp.DocumentUri EditDependence) : IO FileSnapshot := do
  let records ← dependences.foldlM (init := #[]) fun records uri dependence => do
    let some path := filePath? uri | return records
    return records.push { path, dependence, state := ← FileState.readDisk path dependence }
  return { records }

/-- How what each record of `s` is on has changed on disk since `s` was taken, if it has. -/
def changeReasons (s : FileSnapshot) : IO (Array String) :=
  s.records.filterMapM fun r => do
    let now ← FileState.readDisk r.path r.dependence
    if now == r.state then return none
    let what := match r.state, now with
      | .absent, _ => "has been created"
      | _, .absent => "has been deleted"
      | _, _ => s!"has changed{r.dependence.changeLocation}"
    return s!"{fileDisplayName r.path} {what} since this link was made."

/-- The files of `s` which have not changed on disk since `s` was taken, counting a file which was
absent and is now empty as unchanged (see `FileState.unchangedBy`). If `s` was taken of whole files
just before an edit which changes their text was applied, these are the files whose changes are in
the editor, but not yet saved. -/
def unchangedFiles (s : FileSnapshot) : IO (Array System.FilePath) :=
  s.records.filterMapM fun r => do
    let now ← FileState.readDisk r.path r.dependence
    return if r.state.unchangedBy now then some r.path else none

end FileSnapshot

/-- A workspace edit, with what it depends on besides what `editDependencies` finds in the edit
itself, so that it can be checked before it is applied (see `precheck`). -/
structure CheckableWorkspaceEdit extends Lsp.WorkspaceEdit where
  /-- What the edit depends on in some files, besides the text which it changes, e.g. the
  declaration below an insertion. -/
  dependsOn : Array (Lsp.DocumentUri × EditDependence) := #[]

instance : Coe Lsp.WorkspaceEdit CheckableWorkspaceEdit := ⟨({ toWorkspaceEdit := · })⟩

/-- What `edit` depends on in each file which it touches or names in `edit.dependsOn`: all of a
file which it creates, renames or deletes, and otherwise the text before the end of its
last-ending change to the file, together with what `edit.dependsOn` names.

This assumes that each file's text is changed in at most one `TextDocumentEdit`, as LSP intends
(`documentChanges` expresses "changes to n different text documents"), or at least that the
positions of all the text edits to a file refer to its text before `edit`. LSP does not say what
the positions of a later `TextDocumentEdit` to the same file refer to. -/
def editDependencies (edit : CheckableWorkspaceEdit) :
    Std.TreeMap Lsp.DocumentUri EditDependence :=
  let add (dependences : Std.TreeMap Lsp.DocumentUri EditDependence) uri dependence :=
    dependences.alter uri (max · (some dependence))
  let own := edit.allDocumentChanges.foldl (init := ∅) fun dependences change =>
    match change with
    | .edit e => e.edits.foldl (init := dependences) fun dependences textEdit =>
      if textEdit.isTrivial then dependences
      else add dependences e.textDocument.uri (.upTo textEdit.range.end)
    | .create c => add dependences c.uri .whole
    | .rename r => add (add dependences r.oldUri .whole) r.newUri .whole
    | .delete d => add dependences d.uri .whole
  edit.dependsOn.foldl (init := own) fun dependences (uri, dependence) =>
    add dependences uri dependence

/-- What `edit` depends on in the document `doc`, if anything (see `editDependencies`). If `edit`
names `doc` by several URIs, this covers what it depends on through each of them. -/
def documentDependence? (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    Option EditDependence :=
  (editDependencies edit).foldl (init := none) fun dependence? uri dependence =>
    if isDocumentUri doc uri then max dependence? (some dependence) else dependence?

/-- What the files an edit link's edit depends on were like when the link was made, for `precheck`
to compare with what they are like when it is clicked. -/
structure Baseline where
  /-- The text of the current document, which the edit was computed against. -/
  document : FileMap
  /-- The states on disk of what the edit depends on in each file (see `editDependencies`), if the
  edit was known when the link was made. Since which file is the current document is only decided
  when the link is clicked, this may include its file, whose record is then ignored. -/
  disk : FileSnapshot := {}
  deriving Inhabited

/-- How what `edit` depends on has changed since `b` was taken, as seen when the link is clicked
from the document `doc`: in the current document, in the server's copy of its text, and in other
files, on disk. -/
def Baseline.changeReasons (b : Baseline) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    IO (Array String) := do
  let documentReason? := documentDependence? doc edit |>.bind fun dependence => do
    guard (dependence.slice b.document != dependence.slice doc.text)
    return s!"{documentDisplayName doc} has changed{dependence.changeLocation} since this link \
      was made."
  let others : FileSnapshot := { records := b.disk.records.filter (!isDocumentPath doc ·.path) }
  return documentReason?.toArray ++ (← others.changeReasons)

/-- If `edit` would create files without overwriting them (see
`Lean.Lsp.WorkspaceEdit.nonOverwritingCreates`) which already exist, the reason the editor would
refuse it. -/
def existingCreatesReason? (edit : Lsp.WorkspaceEdit) : IO (Option String) := do
  let existing ← (filePaths edit.nonOverwritingCreates).filterM (·.pathExists)
  if existing.isEmpty then return none
  let names := ", ".intercalate (existing.map fileDisplayName).toList
  return s!"{names} already exist{if existing.size == 1 then "s" else ""}."

/-- The files other than the document `doc` whose existing text `edit` changes: those it makes text
edits to without creating them. Neither the server nor the widget can see unsaved changes to them in
the editor. -/
def unseenFiles (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) : Array System.FilePath :=
  let created := edit.createdFiles
  filePaths <| edit.textEditedFiles.filter fun uri =>
    !created.contains uri && !isDocumentUri doc uri

/-- What happens to an edit before it is sent to the editor. -/
inductive Precheck where
  /-- The edit is sent. -/
  | send
  /-- The edit cannot be sent, because of `reason`. -/
  | refuse (reason : String)
  /-- The edit is sent only if the user confirms it, because of `reason`. -/
  | confirm (reason : String)
  deriving Inhabited, BEq, Repr

/-- Whether, and how, an edit link's edit has been applied. -/
inductive AppliedStatus where
  /-- It has not been applied. -/
  | notApplied
  /-- The editor applied it when the link was clicked. -/
  | applied
  /-- The user chose the link's code action, so the editor was given the edit to apply. The server
  is not told whether it applied it. If `mayBeCancelled`, the editor asked the user to confirm the
  edit first, so that it may well not have; otherwise, it almost certainly did. -/
  | chosenAsCodeAction (mayBeCancelled : Bool)
  deriving Inhabited, BEq, Repr

/-- Why applying an edit again needs confirmation, if it does, given that it has been applied as
`status` says. -/
def AppliedStatus.concern? : AppliedStatus → Option String
  | .notApplied => none
  | .applied => "This edit has already been applied."
  | .chosenAsCodeAction false => "This edit has already been applied, as a code action."
  | .chosenAsCodeAction true => "This edit may already have been applied, as a code action."

/-- What `precheck` asks the user to confirm, besides changes to the files an edit depends on. -/
structure PrecheckOptions where
  /-- Whether to ask for confirmation of edits to the existing text of files other than the current
  document, whose unsaved changes cannot be seen (see `unseenFiles`). -/
  confirmUnseen : Bool := true
  /-- Whether the edit has already been applied from the same link, so that applying it again needs
  confirmation (see `AppliedStatus.concern?`). -/
  applied : AppliedStatus := .notApplied
  /-- Whether to send the edit without asking for any confirmation, e.g. because the user has just
  given it. -/
  force : Bool := false
  deriving Inhabited, Repr

/-- Decides whether to send `edit` to an editor with capabilities `caps`, from the document `doc`.

The edit is refused if the editor cannot apply it as intended, or if it would create a file without
overwriting it which already exists. Otherwise, unless `opts.force` is true, the user is asked to
confirm it if

* it has already been applied (`opts.applied`),
* the part of a file which the edit depends on has changed since `baseline?` was taken, if it is
  given (see `Baseline.changeReasons`), or
* `opts.confirmUnseen` is true and the edit changes the existing text of files other than `doc`
  (see `unseenFiles`). -/
def precheck (caps : Lsp.ClientCapabilities) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit)
    (baseline? : Option Baseline) (opts : PrecheckOptions := {}) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .refuse reason
  if let some reason ← existingCreatesReason? edit.toWorkspaceEdit then return .refuse reason
  if opts.force then return .send
  let mut concerns := opts.applied.concern?.toArray
  if let some baseline := baseline? then
    concerns := concerns ++ (← baseline.changeReasons doc edit)
  let unseen := unseenFiles doc edit.toWorkspaceEdit
  if opts.confirmUnseen && !unseen.isEmpty then
    let names := ", ".intercalate (unseen.map fileDisplayName).toList
    concerns := concerns.push s!"Unsaved changes to {names} in the editor cannot be seen from \
      here, and would put this edit in the wrong place."
  return if concerns.isEmpty then .send else .confirm (" ".intercalate concerns.toList)

/-- Guesses why the editor did not apply `edit`, sent from the document `doc`, for when the editor
does not say. (VS Code never does.) Returns `none` if there is no good guess.

* If a file which `edit` creates without overwriting now exists, the editor refused to create it.
* Otherwise, if `edit` needs confirmation, the user cancelled it.
* Otherwise, if `edit` changes the text of `doc`, then `doc` changed in the editor while the edit
  was being sent, so that the edit's version of it (see `Lsp.WorkspaceEdit.withVersion`) was out of
  date. -/
def guessNotAppliedReason? (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) :
    IO (Option String) := do
  if let some reason ← existingCreatesReason? edit then return reason
  if edit.needsConfirmation then return "The edit was cancelled."
  if edit.textEditedFiles.any (isDocumentUri doc) then
    return s!"{documentDisplayName doc} changed in the editor while the edit was being applied."
  return none

end ImportGraph.Widget
