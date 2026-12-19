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
saved. Of those copies, the Lean server sees only the current document's, the one the link is in
(see `CurrentDocument`). For every other file, it sees only what is on disk. (Lean's top-level
server process also sees the copies of other open Lean files, but the file worker that answers the
widget cannot ask it for them.) So:

* Edits to the current document are checked against the server's copy of it. (They also carry its
  version, so that the editor refuses them if it has changed by the time they arrive; see
  `Lean.Lsp.WorkspaceEdit.withVersion`.)
* Edits to other existing files are computed against what is on disk. Unsaved changes to them would
  put the edit in the wrong place, and nothing can detect that. So by default the user is asked to
  confirm such edits (see `precheck`).
* An edit to a file which is not open in the editor may leave its changes unsaved.
  (vscode-languageclient applies the edit with `workspace.applyEdit`, without marking it as a
  refactoring, and VS Code saves only the files of refactorings.) Comparing snapshots of the files
  on disk from before and after the edit shows which (see `FileSnapshot.unchangedFiles`).

## Checks before sending an edit

`precheck` refuses an edit which the editor cannot apply as intended, or which would create a file
which already exists. Otherwise, it asks the user to confirm an edit if the part of a file which it
depends on has changed since the link was made (comparing with a `FileSnapshot` taken then), or if
it changes the existing text of files other than the current document.

The part of a file which an edit depends on (see `FileExtent`) is the whole file if the edit
creates, renames or deletes it. If the edit only changes its text, it is the text up to the end of
the last line the edit reaches: the edit's positions count lines and characters from the start, so
nothing after that matters. In particular, an edit made by a command whose elaboration is reused
after a later part of the document changes still passes, since the text up to that command has not
changed.
-/

open Lean Server

public section

namespace ImportGraph.Widget

/-- The path of a file, normalized with `System.FilePath.normalize` where it enters (from a URI or
a file name), and compared with `==` everywhere else.

`System.FilePath.normalize` only makes the drive letter and the path separators uniform, on Windows.
It does not resolve `.` or `..` segments or symbolic links, so two paths to the same file can still
differ. That does not happen between the URIs the editor sends and the paths the server derives
from them, which spell a document's path the same way. It can happen for an edit whose URI a
metaprogram built from another spelling of a path to the same file, e.g. through a symbolic link,
if that file is the current document. -/
structure NormalPath where
  private mk ::
  /-- The path. -/
  path : System.FilePath
  deriving Inhabited, BEq, Hashable, Repr

namespace NormalPath

/-- The path `path`, normalized. -/
def of (path : System.FilePath) : NormalPath :=
  ⟨path.normalize⟩

instance : ToString NormalPath := ⟨(toString ·.path)⟩

/-- The path of the `file://` URI `uri`, if it is one. -/
def ofUri? (uri : Lsp.DocumentUri) : Option NormalPath :=
  (System.Uri.fileUriToPath? uri).map of

/-- The `file://` URI of the file at `p`. -/
def toUri (p : NormalPath) : Lsp.DocumentUri :=
  System.Uri.pathToUri p.path

end NormalPath

/-- The name of the file at `path`, in backticks, for use in messages. -/
def fileDisplayName (path : NormalPath) : String :=
  s!"`{path.path.fileName.getD path.path.toString}`"

/-- The names of the files `paths`, in backticks and separated by commas, for use in messages. -/
def fileDisplayNames (paths : Array NormalPath) : String :=
  ", ".intercalate (paths.map fileDisplayName).toList

/-- The paths of the `file://` URIs among `uris`. -/
def filePaths (uris : Std.TreeSet Lsp.DocumentUri) : Array NormalPath :=
  uris.foldl (init := #[]) fun paths uri => (NormalPath.ofUri? uri).elim paths paths.push

/-- The part of a file which an edit depends on. -/
inductive FileExtent where
  /-- The whole file. -/
  | whole
  /-- The lines from the start of the file through line `line` (counting from `0`), including
  that line's end. -/
  | throughLine (line : Nat)
  deriving Inhabited, BEq, Repr

/-- The part `extent` of the text `text`. -/
def FileExtent.slice (extent : FileExtent) (text : FileMap) : String.Slice :=
  match extent with
  | .whole => text.source.toSlice
  -- `FileMap.lineStart` counts lines from `1`, so line `line` (counting from `0`) ends where line
  -- `line + 2` starts.
  | .throughLine line => text.source.sliceTo (text.source.pos! (text.lineStart (line + 2)))

/-- The state of a copy of a file. -/
inductive FileState where
  /-- There is no file. -/
  | absent
  /-- There is a file, and `hash` is the hash of the part of its contents in question. -/
  | present (hash : UInt64)
  deriving Inhabited, BEq, Repr

namespace FileState

/-- The state of the part `extent` of a file whose text is `text`. -/
def ofText (text : FileMap) (extent : FileExtent := .whole) : FileState :=
  .present (hash (extent.slice text))

/-- The state of an empty file. -/
def empty : FileState :=
  ofText (FileMap.ofString "")

/-- The current state of the part `extent` of the file at `path` on disk.

Contents which are valid UTF-8 are read as the Lean server reads a document, with `\r\n` line
endings as `\n` (see `Lean.Server.DocumentMeta.text`), so that the state can be compared with the
state of the server's copy of a document. Other contents are hashed whole, as bytes. -/
def readDisk (path : System.FilePath) (extent : FileExtent := .whole) : IO FileState := do
  unless ← path.pathExists do return .absent
  let bytes ← IO.FS.readBinFile path
  let some text := String.fromUTF8? bytes | return .present bytes.hash
  return ofText (FileMap.ofString text.crlfToLf) extent

/-- Whether a file in state `after` has the same contents as one in state `before`, or is empty
having been absent. In other words, whether a text edit to the file has not reached it. -/
def unchangedBy (before after : FileState) : Bool :=
  after == before || (before == .absent && after == .empty)

end FileState

/-- The document a link is in, as the Lean server sees it. -/
structure CurrentDocument where
  /-- The path of the document. -/
  path : NormalPath
  /-- The text of the document, including changes which have not been saved in the editor, with
  `\r\n` line endings as `\n` (as in `Lean.Server.DocumentMeta.text`). -/
  text : FileMap
  deriving Inhabited

namespace CurrentDocument

/-- The document being elaborated. -/
def get : CoreM CurrentDocument :=
  return { path := .of (← getFileName), text := ← getFileMap }

/-- The document `doc`, as `Lean.Server.DocumentMeta.mkInputContext` names it. -/
def ofMeta (doc : DocumentMeta) : CurrentDocument where
  path := .of <| (System.Uri.fileUriToPath? doc.uri).getD doc.uri
  text := doc.text

/-- Whether `path` is the path of `doc`. -/
def isAtPath (doc : CurrentDocument) (path : NormalPath) : Bool :=
  doc.path == path

/-- Whether `uri` is the URI of `doc`. -/
def isAt (doc : CurrentDocument) (uri : Lsp.DocumentUri) : Bool :=
  (NormalPath.ofUri? uri).any doc.isAtPath

/-- The state of the part `extent` of the file at `path` as seen from `doc`: the server's copy if it
is `doc`, and the file on disk otherwise. -/
def read (doc : CurrentDocument) (path : NormalPath) (extent : FileExtent := .whole) :
    IO FileState := do
  if doc.isAtPath path then return .ofText doc.text extent
  FileState.readDisk path.path extent

end CurrentDocument

/-- The state of a part of a file at some moment. -/
structure FileRecord where
  /-- The path of the file. -/
  path : NormalPath
  /-- The part of the file. -/
  extent : FileExtent
  /-- The state of that part. -/
  state : FileState
  deriving Inhabited, BEq, Repr

/-- The states of parts of some files at some moment, as seen from the current document then (see
`CurrentDocument.read`). -/
structure FileSnapshot where
  /-- The parts of the files, with their states. -/
  records : Array FileRecord := #[]
  deriving Inhabited, BEq, Repr

namespace FileSnapshot

/-- The states of the parts `parts` of files, as seen from `doc` now. -/
def take (doc : CurrentDocument) (parts : Array (NormalPath × FileExtent)) :
    IO FileSnapshot := do
  return { records := ← parts.mapM fun (path, extent) =>
    return { path, extent, state := ← doc.read path extent } }

/-- Each record of `s`, with the state of its part of its file as seen from `doc` now.

Whether a file is the current document may differ between `s` and now. Its states can still be
compared, since both hash its contents in the same way (see `FileState.readDisk`), so it is
unchanged if its contents are the same. -/
def compare (s : FileSnapshot) (doc : CurrentDocument) : IO (Array (FileRecord × FileState)) :=
  s.records.mapM fun r => return (r, ← doc.read r.path r.extent)

/-- How each part of a file in `s` has changed since `s` was taken, if it has. -/
def changeReasons (s : FileSnapshot) (doc : CurrentDocument) : IO (Array String) := do
  return (← s.compare doc).filterMap fun (r, now) => do
    guard (now != r.state)
    let what := match r.state, now with
      | .absent, _ => "has been created"
      | _, .absent => "has been deleted"
      | _, _ => match r.extent with
        | .whole => "has changed"
        | .throughLine 0 => "has changed in its first line"
        | .throughLine line => s!"has changed in its first {line + 1} lines"
    return s!"{fileDisplayName r.path} {what} since this link was made."

/-- The files of `s` which have not changed since `s` was taken, counting a file which was absent
and is now empty as unchanged (see `FileState.unchangedBy`). If `s` was taken of whole files just
before an edit which changes their text was applied, these are the files whose changes are in the
editor, but not yet saved. -/
def unchangedFiles (s : FileSnapshot) (doc : CurrentDocument) : IO (Array NormalPath) := do
  return (← s.compare doc).filterMap fun (r, now) =>
    if r.state.unchangedBy now then some r.path else none

end FileSnapshot

/-- The part of each file which `edit` touches that it depends on: the whole file if `edit`
creates, renames or deletes it, and otherwise the lines through the last line its text edits reach.
Files without `file://` URIs are left out. -/
def fileExtents (edit : Lsp.WorkspaceEdit) : Array (NormalPath × FileExtent) :=
  let whole := edit.resourceOperationFiles
  let lines := edit.lastEditedLines
  edit.touchedFiles.foldl (init := #[]) fun extents uri =>
    let extent : FileExtent :=
      if whole.contains uri then .whole else lines[uri]?.elim .whole .throughLine
    (NormalPath.ofUri? uri).elim extents fun path => extents.push (path, extent)

/-- What an edit link expects of the files its edit touches, for `precheck`. -/
inductive Expected where
  /-- Nothing: the edit is not checked. -/
  | nothing
  /-- That the parts of files in `snapshot`, taken when the link was made, are unchanged. -/
  | snapshot (snapshot : FileSnapshot)
  /-- That the part of the current document which the edit depends on is as it was in `doc`, the
  current document when the link was made. For edits which are not known until the link is
  clicked. -/
  | document (doc : CurrentDocument)
  deriving Inhabited

/-- The snapshot to compare with the files `edit` touches now. -/
def Expected.snapshotFor (e : Expected) (edit : Lsp.WorkspaceEdit) : IO FileSnapshot :=
  match e with
  | .nothing => return {}
  | .snapshot s => return s
  | .document doc => FileSnapshot.take doc <| (fileExtents edit).filter (doc.isAtPath ·.1)

/-- If `edit` would create files without overwriting them (see
`Lean.Lsp.WorkspaceEdit.nonOverwritingCreates`) which already exist, the reason the editor would
refuse it. -/
def existingCreatesReason? (edit : Lsp.WorkspaceEdit) : IO (Option String) := do
  let existing ← (filePaths edit.nonOverwritingCreates).filterM (·.path.pathExists)
  if existing.isEmpty then return none
  return s!"{fileDisplayNames existing} already exist{if existing.size == 1 then "s" else ""}."

/-- The files other than `doc` whose text `edit` changes. -/
def textEditedFiles (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : Array NormalPath :=
  (filePaths edit.textEditedFiles).filter (!doc.isAtPath ·)

/-- The files other than `doc` whose existing text `edit` changes: those it makes text edits to
without creating them. Neither the server nor the widget can see unsaved changes to them in the
editor. -/
def unseenFiles (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : Array NormalPath :=
  let created := edit.createdFiles
  (filePaths (edit.textEditedFiles.filter (!created.contains ·))).filter (!doc.isAtPath ·)

/-- What happens to an edit before it is sent to the editor. -/
inductive Precheck where
  /-- The edit is sent. -/
  | send
  /-- The edit cannot be sent, because of `reason`. -/
  | refuse (reason : String)
  /-- The edit is sent only if the user confirms it, because of `reason`. -/
  | confirm (reason : String)
  deriving Inhabited, BEq, Repr

/-- What `precheck` asks the user to confirm, besides changes to the files an edit depends on. -/
structure PrecheckOptions where
  /-- Whether to ask for confirmation of edits to the existing text of files other than the current
  document, whose unsaved changes cannot be seen (see `unseenFiles`). -/
  confirmUnseen : Bool := true
  /-- Whether the edit has already been applied from the same link, so that applying it again needs
  confirmation. -/
  alreadyApplied : Bool := false
  /-- Whether to send the edit without asking for any confirmation, e.g. because the user has just
  given it. -/
  force : Bool := false
  deriving Inhabited, Repr

/-- Decides whether to send `edit` to an editor with capabilities `caps`, from the document `doc`.

The edit is refused if the editor cannot apply it as intended, or if it would create a file without
overwriting it which already exists. Otherwise, unless `opts.force` is true, the user is asked to
confirm it if

* it has already been applied (`opts.alreadyApplied`),
* the part of a file which the edit depends on has changed since the link was made (see
  `Expected`), or
* `opts.confirmUnseen` is true and the edit changes the existing text of files other than `doc`
  (see `unseenFiles`). -/
def precheck (caps : Lsp.ClientCapabilities) (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit)
    (expected : Expected) (opts : PrecheckOptions := {}) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .refuse reason
  if let some reason ← existingCreatesReason? edit then return .refuse reason
  if opts.force then return .send
  let mut concerns := if opts.alreadyApplied then #["This edit has already been applied."] else #[]
  concerns := concerns ++ (← (← expected.snapshotFor edit).changeReasons doc)
  let unseen := unseenFiles doc edit
  if opts.confirmUnseen && !unseen.isEmpty then
    concerns := concerns.push s!"Unsaved changes to {fileDisplayNames unseen} in the editor \
      cannot be seen from here, and would put this edit in the wrong place."
  return if concerns.isEmpty then .send else .confirm (" ".intercalate concerns.toList)

/-- Guesses why the editor did not apply `edit`, sent from the document `doc`, for when the editor
does not say. (VS Code never does.) Returns `none` if there is no good guess.

* If a file which `edit` creates without overwriting now exists, the editor refused to create it.
* Otherwise, if `edit` needs confirmation, the user cancelled it.
* Otherwise, if `edit` changes the text of `doc`, then `doc` changed in the editor while the edit
  was being sent, so that the edit's version of it (see `Lsp.WorkspaceEdit.withVersion`) was out of
  date. -/
def guessNotAppliedReason? (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) :
    IO (Option String) := do
  if let some reason ← existingCreatesReason? edit then return reason
  if edit.needsConfirmation then return "The edit was cancelled."
  if edit.textEditedFiles.any doc.isAt then
    return s!"{fileDisplayName doc.path} changed in the editor while the edit was being applied."
  return none

end ImportGraph.Widget
