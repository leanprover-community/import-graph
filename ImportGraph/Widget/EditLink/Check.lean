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
which already exists. Otherwise, it asks the user to confirm an edit if a file it touches has
changed since the link was made (comparing with a `FileSnapshot` taken then), or if it changes the
existing text of files other than the current document.
-/

open Lean Server

public section

namespace ImportGraph.Widget

/-- The name of the file at `path`, in backticks, for use in messages. -/
def fileDisplayName (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The names of the files `paths`, in backticks and separated by commas, for use in messages. -/
def fileDisplayNames (paths : Array System.FilePath) : String :=
  ", ".intercalate (paths.map fileDisplayName).toList

/-- The paths of the `file://` URIs among `uris`. -/
def filePaths (uris : Array Lsp.DocumentUri) : Array System.FilePath :=
  uris.filterMap System.Uri.fileUriToPath?

/-- The reason given for not applying an edit which would create the existing files `paths`. -/
def alreadyExistReason (paths : Array System.FilePath) : String :=
  s!"{fileDisplayNames paths} already exist{if paths.size == 1 then "s" else ""}."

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

/-- The state of the file at `path` as seen from `doc`: the server's copy if it is `doc`, and the
file on disk otherwise. -/
def read (doc : CurrentDocument) (path : System.FilePath) : IO FileState := do
  if doc.isAtPath path then return .ofText doc.text
  FileState.readDisk path

end CurrentDocument

/-- The states of some files at some moment, as seen from the current document then (see
`CurrentDocument.read`). -/
structure FileSnapshot where
  /-- The files, with their states. -/
  states : Array (System.FilePath × FileState) := #[]
  deriving Inhabited, BEq, Repr

namespace FileSnapshot

/-- The states of the files `paths` as seen from `doc` now. -/
def take (doc : CurrentDocument) (paths : Array System.FilePath) : IO FileSnapshot := do
  return { states := ← paths.mapM fun path => return (path, ← doc.read path) }

/-- Each file of `s`, with its state in `s` and its state as seen from `doc` now.

Whether a file is the current document may differ between `s` and now. Its states can still be
compared, since both hash its contents in the same way (see `FileState.readDisk`), so it is
unchanged if its contents are the same. -/
def compare (s : FileSnapshot) (doc : CurrentDocument) :
    IO (Array (System.FilePath × FileState × FileState)) :=
  s.states.mapM fun (path, before) => return (path, before, ← doc.read path)

/-- How each file of `s` satisfying `only` has changed since `s` was taken, if it has. -/
def changeReasons (s : FileSnapshot) (doc : CurrentDocument)
    (only : System.FilePath → Bool := fun _ => true) : IO (Array String) := do
  return (← s.compare doc).filterMap fun (path, before, now) => do
    guard (only path && now != before)
    let what := match before, now with
      | .absent, _ => "has been created"
      | _, .absent => "has been deleted"
      | _, _ => "has changed"
    return s!"{fileDisplayName path} {what} since this link was made."

/-- The files of `s` which have not changed since `s` was taken, counting a file which was absent
and is now empty as unchanged (see `FileState.unchangedBy`). If `s` was taken just before an edit
which changes the text of its files was applied, these are the files whose changes are in the
editor, but not yet saved. -/
def unchangedFiles (s : FileSnapshot) (doc : CurrentDocument) : IO (Array System.FilePath) := do
  return (← s.compare doc).filterMap fun (path, before, now) =>
    if before.unchangedBy now then some path else none

end FileSnapshot

/-- The files other than `doc` whose text `edit` changes. -/
def textEditedFiles (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : Array System.FilePath :=
  (filePaths edit.textEditedFiles).filter (!doc.isAtPath ·)

/-- The files other than `doc` whose existing text `edit` changes: those it makes text edits to
without creating them. Neither the server nor the widget can see unsaved changes to them in the
editor. -/
def unseenFiles (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit) : Array System.FilePath :=
  let created := filePaths edit.createdFiles
  (textEditedFiles doc edit).filter (!created.contains ·)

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

* a file of `expected` which the edit touches has changed since `expected` was taken, or
* `confirmUnseen` is true and the edit changes the existing text of files other than `doc` (see
  `unseenFiles`). -/
def precheck (caps : Lsp.ClientCapabilities) (doc : CurrentDocument) (edit : Lsp.WorkspaceEdit)
    (expected : FileSnapshot) (confirmUnseen force : Bool) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .refuse reason
  let existing ← (filePaths edit.nonOverwritingCreates).filterM (·.pathExists)
  unless existing.isEmpty do return .refuse (alreadyExistReason existing)
  if force then return .send
  let touched := filePaths edit.touchedFiles
  let mut concerns ← expected.changeReasons doc fun path =>
    touched.any (·.normalize == path.normalize)
  let unseen := unseenFiles doc edit
  if confirmUnseen && !unseen.isEmpty then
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
  let existing ← (filePaths edit.nonOverwritingCreates).filterM (·.pathExists)
  if !existing.isEmpty then return alreadyExistReason existing
  if edit.needsConfirmation then return "The edit was cancelled."
  if edit.textEditedFiles.any doc.isAt then
    return s!"{fileDisplayName doc.path} changed in the editor while the edit was being applied."
  return none

end ImportGraph.Widget
