/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Lsp.DocumentUri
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
* Other files are checked on disk. Unsaved changes to them cannot be seen, and an edit which depends
  on their text may not fit them. So by default the user is asked to confirm such edits (see
  `unseenFiles`).
* An edit to a file which is not open in the editor may leave its changes unsaved.
  (vscode-languageclient applies the edit with `workspace.applyEdit`, without marking it as a
  refactoring, and VS Code saves only the files of refactorings.) Comparing snapshots of the other
  files on disk from before and after the edit shows which (see `FileSnapshot.unchangedFiles`). The
  current document is open in the editor, so its changes are where the user sees them.

Which of the files an edit touches is the current document is decided when the link is clicked,
by comparing their URIs with the document's (see `ImportGraph.Lean.Lsp.DocumentUri.normEq`).

## Checks before sending an edit

`precheck` refuses an edit which the editor cannot apply as intended, or which would create a file
which already exists. Otherwise, it asks the user to confirm an edit if the part of a file which it
depends on has changed since the link was made (see `Baseline`), or if it depends on the existing
text of files other than the current document, which may have unsaved changes (see `unseenFiles`).

What an edit depends on in a file (see `EditDependence` and `editDependencies`) is the whole file
if the edit creates, renames or deletes it. If the edit only changes its text, it is the text before
the end of its last change: the edit's positions count lines and characters from the start, so
nothing after that matters. In particular, an edit made by a command whose elaboration is reused
after a later part of the document changes still passes, since the text up to that command has not
changed. The edit's caller can add to this, e.g. the declaration below an insertion (see
`CheckableWorkspaceEdit`).

## URIs

A file can be named by URIs which escape its path differently: the editor spells the current
document's URI its own way, while a metaprogram typically builds an edit's URIs with
`System.Uri.pathToUri`. So URIs are normalized (see `ImportGraph.Lean.Lsp.DocumentUri.normalize`)
before they are compared (see `ImportGraph.Lean.Lsp.DocumentUri.normEq`) or used as keys, as by
`editDependencies` and `unseenFiles`. The edit sent to the editor keeps the URIs it was given.

Normalizing does not resolve `.` or `..` segments or symbolic links, so the URIs of two different
paths to the same file still differ. That does not happen between the URI of the document and the
URIs a metaprogram derives from its file name, which spell the same path. It can happen for an edit
whose URI a metaprogram built from another path to the same file, e.g. through a symbolic link. If
that file is the current document, the edit's changes to it are treated as changes to another file:
they are checked on disk, the user is asked to confirm them, and they do not carry the document's
version.
-/

open ImportGraph Lean Server

public section

namespace ImportGraph.Widget

/-- The name of the file at `path`, in backticks, for use in messages. -/
def fileDisplayName (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The name of the document `doc`, in backticks, for use in messages: the name of its file, or its
URI if it is not a `file://` URI. -/
def uriDisplayName (uri : Lsp.DocumentUri) : String :=
  (System.Uri.fileUriToPath? uri).elim s!"`{uri}`" fileDisplayName

/-- The name of the document `doc`, in backticks, for use in messages (see `uriDisplayName`). -/
def documentDisplayName (doc : DocumentMeta) : String :=
  uriDisplayName doc.uri

/-- What an edit depends on in a file: if it changes, the edit may no longer do what it was meant
to. Ordered by inclusion, so that `max` gives what two edits depend on together. -/
inductive EditDependence where
  /-- All of the file, e.g. because the edit creates, renames or deletes it. -/
  | whole
  /-- The text before the position `pos`, and whether the file exists. In particular,
  `upTo ⟨0, 0⟩` is only whether the file exists (see `EditDependence.none`). -/
  | upTo (pos : Lsp.Position)
  deriving Inhabited, BEq, Repr

namespace EditDependence

/-- Nothing in the text of the file, only whether it exists: the text before its start. E.g. an
insertion at the start of a file depends on nothing else. -/
protected def none : EditDependence := .upTo ⟨0, 0⟩

/-- Whether `dependence` is on nothing in the text of the file, only on whether it exists (see
`EditDependence.none`). -/
def isNone : EditDependence → Bool
  | .upTo ⟨0, 0⟩ => true
  | _ => false

def cmp : EditDependence → EditDependence → Ordering
  | .upTo pos₁, .upTo pos₂ => compare pos₁ pos₂
  | .whole, .upTo _ => .gt
  | .upTo _, .whole => .lt
  | .whole, .whole => .eq

@[inline] def le (e₁ e₂ : EditDependence) := e₁.cmp e₂ |>.isLE
@[inline] def lt (e₁ e₂ : EditDependence) := e₁.cmp e₂ |>.isLT

protected def max : EditDependence → EditDependence → EditDependence
  | .upTo pos₁, .upTo pos₂ => .upTo (if pos₁ ≤ pos₂ then pos₂ else pos₁)
  | _, _ => .whole

instance : Max EditDependence := ⟨EditDependence.max⟩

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
  /-- The URI of the file. -/
  uri : Lsp.DocumentUri
  /-- The path of the file, which `uri` is a `file://` URI of. -/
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
    let some path := System.Uri.fileUriToPath? uri | return records
    return records.push { uri, path, dependence, state := ← FileState.readDisk path dependence }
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
def unchangedFiles (s : FileSnapshot) : IO (Array Lsp.DocumentUri) :=
  s.records.filterMapM fun r => do
    let now ← FileState.readDisk r.path r.dependence
    return if r.state.unchangedBy now then some r.uri else none

end FileSnapshot

/-- A workspace edit, with what it depends on besides what `editDependencies` finds in the edit
itself, so that it can be checked before it is applied (see `precheck`). -/
structure CheckableWorkspaceEdit extends Lsp.WorkspaceEdit where
  /-- What the edit depends on in some files, besides the text which it changes, e.g. the
  declaration below an insertion. -/
  dependsOn : Array (Lsp.DocumentUri × EditDependence) := #[]

instance : Coe Lsp.WorkspaceEdit CheckableWorkspaceEdit := ⟨({ toWorkspaceEdit := · })⟩

/-- Adds that something depends on `dependence` in the file at `uri` to `dependences`, under the
normalized URI of the file (see "URIs" in the module documentation). -/
private def addDependence (dependences : Std.TreeMap Lsp.DocumentUri EditDependence)
    (uri : Lsp.DocumentUri) (dependence : EditDependence) :
    Std.TreeMap Lsp.DocumentUri EditDependence :=
  dependences.alter uri.normalize (max · (some dependence))

/-- What `edit` depends on in the text which each file has before `edit`: the text before the end
of the last-ending change which `edit` makes to the file, together with what `edit.dependsOn` names.
Files are given by their normalized URIs (see "URIs" in the module documentation), so that a file
named by several URIs has one entry.

Text edits to a file which `edit` has created by then, without `ignoreIfExists` (or with
`overwrite`), are left out: they are to its new text. A file which `edit` has renamed to has the
text of the file renamed, so text edits to it count.

This assumes that each file's text is changed in at most one `TextDocumentEdit`, as LSP intends
(`documentChanges` expresses "changes to n different text documents"), or at least that the
positions of all the text edits to a file refer to its text before `edit`. LSP does not say what
the positions of a later `TextDocumentEdit` to the same file refer to. -/
def textDependencies (edit : CheckableWorkspaceEdit) :
    Std.TreeMap Lsp.DocumentUri EditDependence :=
  let (own, _) := edit.allDocumentChanges.foldl
    (init := ((∅ : Std.TreeMap Lsp.DocumentUri EditDependence), (∅ : Std.TreeSet Lsp.DocumentUri)))
    fun (dependences, created) change =>
      match change with
      | .edit e =>
        if created.contains e.textDocument.uri.normalize then (dependences, created) else
        let dependences := e.edits.foldl (init := dependences) fun dependences textEdit =>
          if textEdit.isTrivial then dependences
          else addDependence dependences e.textDocument.uri (.upTo textEdit.range.end)
        (dependences, created)
      | .create c =>
        if c.options?.any (fun o => o.ignoreIfExists && !o.overwrite) then (dependences, created)
        else (dependences, created.insert c.uri.normalize)
      | _ => (dependences, created)
  edit.dependsOn.foldl (init := own) fun dependences (uri, dependence) =>
    addDependence dependences uri dependence

/-- What `edit` depends on in each file which it touches or names in `edit.dependsOn`: all of a
file which it creates, renames or deletes, and otherwise what it depends on in the file's text (see
`textDependencies`). Files are given by their normalized URIs. -/
def editDependencies (edit : CheckableWorkspaceEdit) :
    Std.TreeMap Lsp.DocumentUri EditDependence :=
  edit.allDocumentChanges.foldl (init := textDependencies edit) fun dependences change =>
    match change with
    | .edit _ => dependences
    | .create c => addDependence dependences c.uri .whole
    | .rename r => addDependence (addDependence dependences r.oldUri .whole) r.newUri .whole
    | .delete d => addDependence dependences d.uri .whole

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
  let documentReason? := (editDependencies edit)[doc.uri.normalize]? |>.bind fun dependence => do
    guard (dependence.slice b.document != dependence.slice doc.text)
    return s!"{documentDisplayName doc} has changed{dependence.changeLocation} since this link \
      was made."
  let others : FileSnapshot := { records := b.disk.records.filter (!·.uri.normEq doc.uri) }
  return documentReason?.toArray ++ (← others.changeReasons)

/-- If `edit` would create files without overwriting them (see
`Lean.Lsp.WorkspaceEdit.nonOverwritingCreates`) which already exist, the reason the editor would
refuse it. -/
def existingCreatesReason? (edit : Lsp.WorkspaceEdit) : IO (Option String) := do
  let existing ← edit.nonOverwritingCreates.toArray.filterMap System.Uri.fileUriToPath?
    |>.filterM (·.pathExists)
  if existing.isEmpty then return none
  let names := ", ".intercalate (existing.map fileDisplayName).toList
  return s!"{names} already exist{if existing.size == 1 then "s" else ""}."

/-- The files other than the document `doc` on whose existing text `edit` depends (see
`textDependencies`), by their normalized URIs. Neither the server nor the widget can see unsaved
changes to them in the editor, which `edit` may not fit. (They exist only if the file is open.)

For a file other than `doc`, by what `edit` does to it, it is in `unseenFiles`

* if `edit` edits its text other than by inserting at its start, or `edit.dependsOn` names its text
  beyond its start;
* not if `edit` only inserts at its start: the insertions fit any text;
* not if `edit` creates it, without `ignoreIfExists` or with `overwrite`, and then edits its text:
  the edits are to its new text;
* if `edit` creates it with `ignoreIfExists` and without `overwrite`, and then edits its text beyond
  its start: if it exists, the edits are to its existing text;
* if `edit` renames a file to it, and then edits its text beyond its start: its text is that of the
  file renamed;
* not if `edit` renames or deletes it without editing its text: nothing relies on its text.

This holds whether or not it has a `file://` URI: one which does not, e.g. another untitled
document, has no text but the editor's, which the server never sees. The document `doc` is never
in `unseenFiles`, since the server sees its text. -/
def unseenFiles (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) : Array Lsp.DocumentUri :=
  (textDependencies edit).foldl (init := #[]) fun uris uri dependence =>
    if dependence.isNone || uri.normEq doc.uri then uris else uris.push uri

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
  /-- Whether to ask for confirmation of edits which depend on the existing text of files other than
  the current document, whose unsaved changes cannot be seen (see `unseenFiles`). -/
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
* `opts.confirmUnseen` is true and the edit depends on the existing text of files other than `doc`
  (see `unseenFiles`). -/
def precheck (caps : Lsp.ClientCapabilities) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit)
    (baseline? : Option Baseline) (opts : PrecheckOptions := {}) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .refuse reason
  if let some reason ← existingCreatesReason? edit.toWorkspaceEdit then return .refuse reason
  if opts.force then return .send
  let mut concerns := opts.applied.concern?.toArray
  if let some baseline := baseline? then
    concerns := concerns ++ (← baseline.changeReasons doc edit)
  let unseen := unseenFiles doc edit
  if opts.confirmUnseen && !unseen.isEmpty then
    let names := ", ".intercalate (unseen.map uriDisplayName).toList
    concerns := concerns.push s!"If {names} {if unseen.size == 1 then "has" else "have"} unsaved \
      changes in the editor, this edit may not fit them: they cannot be seen from here."
  return if concerns.isEmpty then .send else .confirm (" ".intercalate concerns.toList)

/-- Guesses why the editor did not apply `edit`, sent from the document `doc`, for when the editor
does not say (VS Code never does), and `edit` creates no file which now exists (see
`existingCreatesReason?`). Returns `none` if there is no good guess.

* If `edit` needs confirmation, the user cancelled it.
* Otherwise, if `edit` changes the text of `doc`, then `doc` changed in the editor while the edit
  was being sent, so that the edit's version of it (see `Lsp.WorkspaceEdit.withVersion`) was out of
  date. -/
def guessNotAppliedReason? (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) :
    Option String :=
  if edit.needsConfirmation then some "The edit was cancelled."
  else if edit.textEditedFiles.any (·.normEq doc.uri) then
    some s!"{documentDisplayName doc} changed in the editor while the edit was being applied."
  else none

end ImportGraph.Widget
