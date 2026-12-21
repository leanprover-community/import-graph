/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Lsp.DocumentUri
public import ImportGraph.Lean.Lsp.WorkspaceEdit
public import Lean.Server.Utils
import Lean.Elab.ErrorUtils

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
  arrive (see `Lsp.WorkspaceEdit.fillMissingVersions`).
* Other files are checked on disk. If one is open in an editor buffer, the server cannot see the
  buffer, but the editor applies an edit to the buffer's text. If that has unsaved changes, an edit
  which depends on the file's text may then land elsewhere than meant, since its positions were
  computed from the text on disk, or no longer make sense. So by default the user is asked to
  confirm such edits (see `diskTextDependencies`).
* An edit to a file which is not open in the editor may leave its changes unsaved.
  (vscode-languageclient applies the edit with `workspace.applyEdit`, without marking it as a
  refactoring, and VS Code saves only the files of refactorings.) Comparing snapshots of the other
  files on disk from before and after the edit shows which (see
  `FileSnapshot.filesNotReceivingText`). The current document is open in the editor, so its changes
  are where the user sees them.

Which of the files an edit touches is the current document is decided when the link is clicked,
by comparing their URIs with the document's (see `Lsp.DocumentUri.normEq`).

## Checks before sending an edit

`precheck` refuses an edit which the editor cannot apply as intended (`Precheck.unsupported`), or
which would create a file which already exists (`Precheck.filesAlreadyExist`). Otherwise, it asks
the user to confirm an edit if the part of a file which it depends on has changed since the link
was made (see `Baseline`), or if it depends on text which the server read from disk, which an
editor buffer, if there is one, may differ from (see `diskTextDependencies`).

What an edit depends on in a file (see `FileRegion` and `editDependencies`) is the whole file
if the edit renames or deletes it. If the edit changes its existing text, it is the lines which
its changes touch, read at the same line numbers (see `landing`): the edit's positions count lines,
and characters within a line, so its changes land on the same text as long as those lines are as
they were and as many lines are above them. Changes elsewhere, e.g. typing in other lines, do not
matter. The edit's caller can add to this, e.g. the declaration below an insertion, or the text
above it when that changes what the insertion means (see
`CheckableWorkspaceEdit.extraDependencies`).

The lines an edit's changes touch say where its changes land (see
`textDependencies`); everything else it depends on says whether it still does what it was meant to
(see `otherDependencies`). The editor's preview of an edit shows the former, so when the editor asks
the user to confirm an edit, the widget does not ask about changes to it (see
`Concerns.notShownInPreview`). So the two are recorded and compared separately (see `Baseline`).

A file which the edit creates is not depended on: what creating it needs is that it does not exist
when the edit is sent, not that it is as it was when the link was made, and `precheck` checks that
directly (see `alreadyExistingCreatedFiles`).

## URIs

A file can be named by URIs which escape its path differently: the editor spells the current
document's URI its own way, while a metaprogram typically builds an edit's URIs with
`System.Uri.pathToUri`. So URIs are normalized (see `Lsp.DocumentUri.normalize`)
before they are compared (see `Lsp.DocumentUri.normEq`) or used as keys, as by
`editDependencies` and `diskTextDependencies`. The edit sent to the editor keeps the URIs it was
given.

Normalizing does not resolve `.` or `..` segments or symbolic links, so the URIs of two different
paths to the same file still differ. That does not happen between the URI of the document and the
URIs a metaprogram derives from its file name, which spell the same path. It can happen for an edit
whose URI a metaprogram built from another path to the same file, e.g. through a symbolic link. If
that file is the current document, the edit's changes to it are treated as changes to another file:
they are checked on disk, the user is asked to confirm them, and they do not carry the document's
version.
-/

open ImportGraph Lean Server Lean.Internal.ErrorUtils

public section

namespace ImportGraph

/--
Updates the `TextEdit`s for `doc` in `edit` that don't have a version to the version of `doc`.
-/
def Lean.Lsp.WorkspaceEdit.fillMissingVersion (edit : Lean.Lsp.WorkspaceEdit)
    (doc : DocumentMeta) : Lean.Lsp.WorkspaceEdit :=
  edit.fillMissingVersions fun uri => if uri.normEq doc.uri then some doc.version else none

/-- The last component of `path`, if possible, in backticks, for use in messages. -/
def System.FilePath.toDisplayString (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The name of the document `doc` as a filename if possible, in backticks, for use in messages. -/
def Lean.Lsp.DocumentUri.toDisplayString (uri : Lean.Lsp.DocumentUri) : String :=
  (System.Uri.fileUriToPath? uri).elim s!"`{uri}`" (·.toDisplayString)

/-- The name of the document `doc`, in backticks, for use in messages (see
`ImportGraph.Lsp.DocumentUri.toDisplayString`). -/
def Lean.Server.DocumentMeta.toDisplayString (doc : DocumentMeta) : String :=
  doc.uri.toDisplayString

namespace Widget

/-- A range within a file which an edit depends on. We use this to perform up-to-date checking for
potentially stale edits. -/
structure FileRegion where
  /-- Where the region starts. -/
  start : Lsp.Position
  /-- Where the region stops. If `none`, the region is interpreted as including the rest of the
  file.

  Note that recording the last position in the file may not be sufficient to represent "the rest of
  the file" in the case that the file is appended to, so `none` should be used instead. -/
  stop? : Option Lsp.Position
deriving Inhabited, BEq, Repr

namespace FileRegion

instance : Coe Lsp.Range FileRegion := ⟨fun range => ⟨range.start, some range.end⟩⟩

/-- All of the file. (This does not include a `stop?` position, and so is sensitive to appends.) -/
def whole : FileRegion := ⟨⟨0, 0⟩, none⟩

/-- All text before `stop`. -/
def upTo (stop : Lsp.Position) : FileRegion := ⟨⟨0, 0⟩, some stop⟩

/-- Whether `r` is necessarily free of any text. Note that this still expresses a sensitivity to
whether the file exists or not. -/
def isEmpty (r : FileRegion) : Bool := r.stop?.any (· ≤ r.start)

/-- The text in `text` which `r` depends on.

If `r` accidentally expresses a dependence longer than the text itself, the text is read up to its
end. Likewise, a position past the end of a line is read as the end of the line. -/
def slice (r : FileRegion) (text : FileMap) : String.Slice :=
  letI pos (p : Lsp.Position) : text.source.Pos :=
    (text.source.pos? (text.lspPosToUtf8Pos p)).getD text.source.endPos
  match r.stop? with
  | some stop => (text.source.slice? (pos r.start) (pos stop)).getD "".toSlice
  | none => text.source.sliceFrom (pos r.start)

end FileRegion

/-- The state of a file on disk, including hashes of the regions `regions` we want to record the
state of. -/
inductive FileStateOf (regions : Array FileRegion) where
  /-- Records that there is no file. -/
  | absent
  /-- Records that there is a file, and `hashes` are the hashes of the regions `regions` of its
  contents, in order. Empty `regions` means that we only care whether the file exists or not. -/
  | present (hashes : Vector UInt64 regions.size)
deriving Inhabited, BEq, Repr

namespace FileStateOf

/-- The state of the regions `regions` (given that the file exists). -/
def ofText (text : FileMap) (regions : Array FileRegion) : FileStateOf regions :=
  .present (regions.toVector.map fun region => hash (region.slice text))

/-- The current state of the regions `regions` in the file at `path` on disk. If the file is not
found, the state is `.absent`. -/
def readDisk (path : System.FilePath) (regions : Array FileRegion) : IO (FileStateOf regions) := do
  unless ← path.pathExists do return .absent
  let bytes ← IO.FS.readBinFile path
  let some text := String.fromUTF8? bytes
    | return .present (regions.toVector.map fun _ => bytes.hash)
  -- Handle line endings the way the server does. Note that this gives us correct Lsp positions.
  return ofText (.ofString text.crlfToLf) regions

/-- Whether a file in state `after` has received text since it was in state `before`. If it was
created but is still empty, it is not considered to have received text. A file which was deleted
has not received text. -/
def receivedTextAfter {regions : Array FileRegion} (after before : FileStateOf regions) : Bool :=
  match after, before with
  | .absent, _ => false
  | _, .absent => after != ofText (FileMap.ofString "") regions
  | _, _ => after != before

/-- The hashes of `s`, if the file exists, without the regions they are of. -/
def hashes? : FileStateOf regions → Option (Array UInt64)
  | .absent => none
  | .present hashes => some hashes.toArray

end FileStateOf

/-- A file location visible to the language server together with certain regions of interest, as
well as the hashed state of those regions at some given moment (if present). -/
structure FileRecord where
  /-- The URI of the file. Note: if using a path, prefer `FileRecord.path` rather than parsing. -/
  uri : Lsp.DocumentUri
  /-- The path of the file.

  This is to some extent redundant with `FileRecord.uri`, but (1) URIs may not be normalized, so
  there might be some discrepancy (2) it lets us avoid handling the failure branch that comes with
  re-parsing URIs into paths when extracting a path. -/
  path : System.FilePath
  /-- The regions of interest in the given file. -/
  regions : Array FileRegion
  /-- The hashed state of the regions of interest, or `.absent` if the file is absent. -/
  state : FileStateOf regions
deriving Inhabited, Repr

-- Note: `deriving BEq` needs `LawfulBEq Lsp.Position` but that can't be derived down here, since
-- the `.beq` helper is not exposed.
instance : BEq FileRecord where
  beq a b :=
    a.uri == b.uri && a.path == b.path && a.regions == b.regions
      && a.state.hashes? == b.state.hashes?

/-- How what an edit depends on in a file has changed since its link was made (see
`DependencyChange`). -/
inductive DependencyChangeKind where
  /-- The file did not exist, and now does. -/
  | created
  /-- The file existed, and now does not. -/
  | deleted
  /-- The file exists, as it did, but the text of `regions`, which the edit depends on, is
  different. -/
  | changed (regions : Array FileRegion)
deriving Inhabited, BEq, Repr

/-- The kind of file change which `kind` is, as LSP reports a change to a watched file, forgetting
where a change is. -/
def DependencyChangeKind.toFileChangeType : DependencyChangeKind → Lsp.FileChangeType
  | .created => .Created
  | .deleted => .Deleted
  | .changed _ => .Changed

/-- A change, since an edit link was made, to what its edit depends on in the file at `uri`. -/
structure DependencyChange where
  /-- The file, by its normalized URI. -/
  uri : Lsp.DocumentUri
  /-- How it changed. -/
  kind : DependencyChangeKind
deriving Inhabited, BEq, Repr

/-- The lines which `regions` touch, counted from `1`, with lines which overlap or follow each other
merged, for messages: e.g. `"lines 3–5 and 9"`, or `none` if they include the whole file or no
text.

Note that we do not provide a more granular report since we do not want to impose the necessary
dependence on a `FileMap` that would be necessary to convert `FileRegion`'s `Lsp.Position` data to
diagnostic-style `Lean.Position`s. -/
private def linesDescription (regions : Array FileRegion) : Option String := Id.run do
  if regions.contains .whole then return none
  -- The first and last line of each region with text; `none` for a last line at the end.
  let spans : Array (Nat × Option Nat) := regions.filterMap fun r =>
    if r.isEmpty then none else
    some (r.start.line + 1, r.stop?.map fun stop =>
      if stop.character == 0 then stop.line else stop.line + 1)
  let mut merged : Array (Nat × Option Nat) := #[]
  for (first, last?) in spans.qsort (·.1 < ·.1) do
    match merged.back? with
    | some (f, some l) =>
      if first ≤ l + 1 then merged := merged.pop.push (f, last?.map (max l ·))
      else merged := merged.push (first, last?)
    | some (_, none) => pure ()
    | none => merged := merged.push (first, last?)
  let parts := merged.map fun
    | (first, none) => s!"{first} onwards"
    | (first, some last) => if last ≤ first then s!"{first}" else s!"{first}–{last}"
  let some last := parts.back? | return none
  let several := parts.size > 1 || merged.any fun (first, last?) => last?.all (first < ·)
  let lines := if parts.size == 1 then last else s!"{", ".intercalate parts.pop.toList} and {last}"
  return s!"line{if several then "s" else ""} {lines}"

/-- A sentence saying what `change` is, for messages. -/
def DependencyChange.message (change : DependencyChange) : String :=
  let what := match change.kind with
    | .created => "has been created"
    | .deleted => "has been deleted"
    | .changed regions => match linesDescription regions with
      | some lines => s!"has changed in {lines}"
      | none => "has changed"
  s!"{change.uri.toDisplayString} {what} since this link was made."

/-- The states on disk of what dependences are on in some files, at some moment. -/
structure FileSnapshot where
  /-- The parts of the files, with their states. -/
  records : Array FileRecord := #[]
deriving Inhabited, BEq, Repr

namespace FileSnapshot

/-- The states on disk now of what `dependences` are on, in the files given by their URIs. Files
without `file://` URIs are left out. -/
def take (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion)) : IO FileSnapshot := do
  let records ← dependences.foldlM (init := #[]) fun records uri regions => do
    let some path := System.Uri.fileUriToPath? uri | return records
    return records.push { uri, path, regions, state := ← FileStateOf.readDisk path regions }
  return { records }

/-- How what each record of `s` is on has changed on disk since `s` was taken, if it has. -/
def changes (s : FileSnapshot) : IO (Array DependencyChange) :=
  s.records.filterMapM fun r => do
    let now ← FileStateOf.readDisk r.path r.regions
    if now == r.state then return none
    let kind := match r.state, now with
      | .absent, _ => .created
      | _, .absent => .deleted
      | .present before, .present after =>
        .changed <| (r.regions.toVector.zip (before.zip after)).toArray.filterMap
          fun (region, before, after) => if before == after then none else some region
    return some { uri := r.uri.normalize, kind }

/-- The files of `s` which exist on disk, but have not received text since the snapshot `s` was
taken (see `FileStateOf.receivedTextAfter`). (A file that has been created but is empty has not
received text.)

This state of affairs may be of interest when e.g. a `WorkspaceEdit`'s text edit is applied in the
editor's buffer and is not yet saved to disk. -/
def filesNotReceivingText (s : FileSnapshot) : IO (Array Lsp.DocumentUri) :=
  s.records.filterMapM fun r => do
    let now ← FileStateOf.readDisk r.path r.regions
    return if now == .absent || now.receivedTextAfter r.state then none else some r.uri

end FileSnapshot

/-- A workspace edit, with what it depends on besides what it changes, so that it can be checked
before it is applied (see `precheck`). -/
structure CheckableWorkspaceEdit extends Lsp.WorkspaceEdit where
  /-- What the edit depends on in some files, besides what `textDependencies` and
  `otherDependencies` find in the edit itself, e.g. the declaration below an insertion. -/
  extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]

instance : Coe Lsp.WorkspaceEdit CheckableWorkspaceEdit := ⟨({ toWorkspaceEdit := · })⟩

/-- Adds that something depends on `dependence` in the file at `uri` to `dependences`, under the
normalized URI of the file (see "URIs" in the module documentation). -/
private def addDependence (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion))
    (uri : Lsp.DocumentUri) (dependence : Array FileRegion) :
    Std.TreeMap Lsp.DocumentUri (Array FileRegion) :=
  dependences.alter uri.normalize fun d? => some (d?.getD #[] ++ dependence)

/-- Adds what `extra` names to `dependences`, as `addDependence` does. -/
private def addDependences (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion))
    (extra : Array (Lsp.DocumentUri × FileRegion)) :
    Std.TreeMap Lsp.DocumentUri (Array FileRegion) :=
  extra.foldl (init := dependences) fun dependences (uri, region) =>
    addDependence dependences uri #[region]

/-- What a text edit replacing `range` depends on for its change to land where it is meant to: the
lines `range` touches, read at the same line numbers. Then each position in `range` points at the
same characters, whatever else in the file has changed, as long as the lines above are as many.

`range` ends at the start of a line only if it removes the line break before it, so that line itself
is not touched. An insertion at the start of the file lands there whatever the file's text is, so
it depends only on whether the file exists. -/
def landing (range : Lsp.Range) : Option FileRegion :=
  let { start, «end» } := range
  if start == ⟨0, 0⟩ && «end» == ⟨0, 0⟩ then none else
  let stop := if «end».character == 0 && start.line < «end».line then «end» else ⟨«end».line + 1, 0⟩
  some ⟨⟨start.line, 0⟩, some stop⟩

/-- What `edit` depends on in the text which each file has before `edit`, for its changes to land
where they are meant to: what each of its text edits to the file depends on (see `landing`). Files
are given by their normalized URIs (see "URIs" in the module documentation), so
that a file named by several URIs has one entry.

Text edits to a file which `edit` has created by then, without `ignoreIfExists` (or with
`overwrite`), are left out: they are to its new text. A file which `edit` has renamed to has the
text of the file renamed, so text edits to it count.

This assumes that each file's text is changed in at most one `TextDocumentEdit`, as LSP intends
(`documentChanges` expresses "changes to n different text documents"), or at least that the
positions of all the text edits to a file refer to its text before `edit`. LSP does not say what
the positions of a later `TextDocumentEdit` to the same file refer to. -/
def textDependencies (edit : Lsp.WorkspaceEdit) : Std.TreeMap Lsp.DocumentUri (Array FileRegion) :=
  let (dependences, _) := edit.allDocumentChanges.foldl
    (init :=
      ((∅ : Std.TreeMap Lsp.DocumentUri (Array FileRegion)), (∅ : Std.TreeSet Lsp.DocumentUri)))
    fun (dependences, created) change =>
      match change with
      | .edit e =>
        if created.contains e.textDocument.uri.normalize then (dependences, created) else
        let dependences := e.edits.foldl (init := dependences) fun dependences textEdit =>
          if textEdit.isTrivial then dependences else
          addDependence dependences e.textDocument.uri (landing textEdit.range).toArray
        (dependences, created)
      | .create c =>
        if c.options?.any (fun o => o.ignoreIfExists && !o.overwrite) then (dependences, created)
        else (dependences, created.insert c.uri.normalize)
      | _ => (dependences, created)
  dependences

/-- What `edit` depends on besides `textDependencies edit.toWorkspaceEdit`, for it to still do what
it was meant to: what `edit.extraDependencies` names, and all of each file which `edit` renames (by
either name) or deletes. Files are given by their normalized URIs.

Creating a file depends on nothing: the file must not exist when the edit is sent, whatever it was
like when the link was made, which `alreadyExistingCreatedFiles` checks. -/
def otherDependencies (edit : CheckableWorkspaceEdit) :
    Std.TreeMap Lsp.DocumentUri (Array FileRegion) :=
  let dependences := addDependences ∅ edit.extraDependencies
  edit.allDocumentChanges.foldl (init := dependences) fun dependences change =>
    match change with
    | .edit _ | .create _ => dependences
    | .rename r => addDependence (addDependence dependences r.oldUri #[.whole]) r.newUri #[.whole]
    | .delete d => addDependence dependences d.uri #[.whole]

/-- Everything `edit` depends on in each file which it touches or names in
`edit.extraDependencies`: `textDependencies` and `otherDependencies` together. Files are given by
their normalized URIs. -/
def editDependencies (edit : CheckableWorkspaceEdit) :
    Std.TreeMap Lsp.DocumentUri (Array FileRegion) :=
  (otherDependencies edit).foldl (init := textDependencies edit.toWorkspaceEdit) addDependence

/-- What the files an edit link's edit depends on were like when the link was made, for `precheck`
to compare with what they are like when it is clicked.

What the edit depends on for its changes to land where they are meant to, and what else it depends
on, are recorded separately (see `textDependencies` and `otherDependencies`), so that changes to
each can be told apart: a file depended on both ways has a record of each. -/
structure Baseline where
  /-- The text of the current document, which the edit was computed against. -/
  document : FileMap
  /-- The states on disk of what the edit depends on for its changes to land where they are meant
  to (see `textDependencies`), if the edit was known when the link was made. Since which file is the
  current document is only decided when the link is clicked, this may include its file, whose
  record is then ignored, as in `otherDisk`. -/
  textDisk : FileSnapshot := {}
  /-- The states on disk of what else the edit depends on (see `otherDependencies`), if the edit was
  known when the link was made. -/
  otherDisk : FileSnapshot := {}
deriving Inhabited

namespace Baseline

/-- A baseline for `edit`, computed against the text `document` of the current document, with the
states on disk of what `edit` depends on. -/
def take (document : FileMap) (edit : CheckableWorkspaceEdit) : IO Baseline :=
  return {
    document
    textDisk := ← FileSnapshot.take (textDependencies edit.toWorkspaceEdit)
    otherDisk := ← FileSnapshot.take (otherDependencies edit) }

/-- How what `dependences` names has changed since `b` was taken, given the records `disk` of it,
as seen when the link is clicked from the document `doc`: in the current document, in the server's
copy of its text, and in other files, on disk. -/
private def changesIn (b : Baseline) (disk : FileSnapshot)
    (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion)) (doc : DocumentMeta) :
    IO (Array DependencyChange) := do
  let uri := doc.uri.normalize
  let documentChange? : Option DependencyChange := dependences[uri]? |>.bind fun dependence => do
    let changed := dependence.filter fun region =>
      region.slice b.document != region.slice doc.text
    guard !changed.isEmpty
    return { uri, kind := .changed changed }
  let others : FileSnapshot := { records := disk.records.filter (!·.uri.normEq doc.uri) }
  return documentChange?.toArray ++ (← others.changes)

/-- How what `edit` depends on for its changes to land where they are meant to (see
`textDependencies`) has changed since `b` was taken, as seen when the link is clicked from the
document `doc` (see `changesIn`). -/
def textChanges (b : Baseline) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    IO (Array DependencyChange) :=
  b.changesIn b.textDisk (textDependencies edit.toWorkspaceEdit) doc

/-- How what else `edit` depends on (see `otherDependencies`) has changed since `b` was taken, as
seen when the link is clicked from the document `doc` (see `changesIn`). -/
def otherChanges (b : Baseline) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    IO (Array DependencyChange) :=
  b.changesIn b.otherDisk (otherDependencies edit) doc

end Baseline

/-- The files which `edit` would attempt and fail to create due to already existing (and the `edit`
not declaring that it would overwrite the file). Files without `file://` URIs are
ignored. -/
def alreadyExistingCreatedFiles (edit : Lsp.WorkspaceEdit) : IO (Array Lsp.DocumentUri) :=
  edit.exclusivelyCreatedFiles.toArray.filterM fun uri =>
    (System.Uri.fileUriToPath? uri).elim (pure false) (·.pathExists)

/-- A sentence saying that the files `files` already exist, for messages. -/
def alreadyExistingFilesMessage (files : Array Lsp.DocumentUri) : String :=
  let names := (files.map (·.toDisplayString)).toList.toOxford
  s!"{names} already exist{if files.size == 1 then "s" else ""}."

/-- The files on whose text, as the server reads it from disk, `edit` depends, by their normalized
URIs: those other than the document `doc` on whose existing text `edit` depends (see
`textDependencies` and `CheckableWorkspaceEdit.extraDependencies`). The server knows the text of a
file other than `doc` only from disk. If the file is open in an editor buffer, neither the server
nor the widget can see the buffer, but the editor applies `edit` to the buffer's text: if that has
unsaved changes, `edit`'s positions, computed from the text on disk, may point elsewhere than meant,
and what it depends on may have changed.

For a file other than `doc`, by what `edit` does to it, it is in `diskTextDependencies`

* if `edit` edits its text other than by inserting at its start, or `edit.extraDependencies` names
  its text beyond its start;
* not if `edit` only inserts at its start: the start of a file is the same, whatever its text;
* not if `edit` creates it, without `ignoreIfExists` or with `overwrite`, and then edits its text:
  the edits are to its new text;
* if `edit` creates it with `ignoreIfExists` and without `overwrite`, and then edits its text beyond
  its start: if it exists, the edits are to its existing text;
* if `edit` renames a file to it, and then edits its text beyond its start: its text is that of the
  file renamed;
* not if `edit` renames or deletes it without editing its text: nothing relies on its text.

This holds whether or not it has a `file://` URI. One which does not, e.g. another untitled
document, has no text on disk: the server knows none of its text. The document `doc` is never
in `diskTextDependencies`, since the server sees its text. -/
def diskTextDependencies (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    Array Lsp.DocumentUri :=
  let dependences := addDependences (textDependencies edit.toWorkspaceEdit) edit.extraDependencies
  dependences.foldl (init := #[]) fun uris uri dependence =>
    if dependence.all (·.isEmpty) || uri.normEq doc.uri then uris else uris.push uri

/-- Whether, and how, an edit link's edit has been applied. -/
inductive AppliedStatus where
  /-- It has not been applied. -/
  | notApplied
  /-- The editor applied it when the link was clicked. -/
  | applied
  /-- The user chose the link's code action, so the editor was given the edit to apply. The server
  is not told whether it applied it. -/
  | requestedAsCodeAction
deriving Inhabited, BEq, Repr

/-- Why applying an edit again needs confirmation, if it does, given that it has been applied as
`status` says. -/
def AppliedStatus.concern? : AppliedStatus → Option String
  | .notApplied => none
  | .applied => "This edit has already been applied."
  | .requestedAsCodeAction => "This edit has already been requested as a code action."

/-- What `precheck` finds which the user may be asked to confirm an edit despite, before it is
sent. -/
structure Concerns where
  /-- Whether, and how, the edit has already been applied from the same link. -/
  applied : AppliedStatus := .notApplied
  /-- How what the edit depends on for its changes to land where they are meant to has changed since
  its link was made (see `Baseline.textChanges`). -/
  textChanges : Array DependencyChange := #[]
  /-- How what else the edit depends on has changed since its link was made (see
  `Baseline.otherChanges`). -/
  otherChanges : Array DependencyChange := #[]
  /-- The files on whose text, as read from disk, the edit depends; an editor buffer, if there is
  one, may differ from it (see `diskTextDependencies`). -/
  diskTextDependencies : Array Lsp.DocumentUri := #[]
deriving Inhabited, BEq, Repr

/-- When the user is asked to confirm an edit before it is sent, on account of its `Concerns`: one
field for each kind of concern. -/
structure ConfirmConfig where
  /-- Whether to ask if the edit has already been applied from the same link. -/
  ifAlreadyApplied : Bool := true
  /-- Whether to ask if what the edit depends on has changed since its link was made. -/
  ifDependenciesChanged : Bool := true
  /-- Whether to ask if the edit depends on text which the server read from disk, which an editor
  buffer, if there is one, may differ from (see `diskTextDependencies`). -/
  ifDependsOnDiskText : Bool := true
deriving Inhabited, BEq, Repr

namespace Concerns

/-- Whether there are no concerns. -/
def isEmpty (c : Concerns) : Bool :=
  c.applied == .notApplied && c.textChanges.isEmpty && c.otherChanges.isEmpty &&
    c.diskTextDependencies.isEmpty

/-- The concerns of `c` which `cfg` says to confirm the edit despite. -/
def filter (c : Concerns) (cfg : ConfirmConfig) : Concerns where
  applied := if cfg.ifAlreadyApplied then c.applied else .notApplied
  textChanges := if cfg.ifDependenciesChanged then c.textChanges else #[]
  otherChanges := if cfg.ifDependenciesChanged then c.otherChanges else #[]
  diskTextDependencies :=
    if cfg.ifDependsOnDiskText then c.diskTextDependencies else #[]

/-- The concerns of `c` which the editor's preview of the edit does not show. When the editor asks
the user to confirm an edit (see `Lsp.WorkspaceEdit.requireConfirmation`), it shows the edit against
its own copies of the files, unsaved changes included, so that the user sees where its changes land.
So it shows the changes in `textChanges` to text, and the text read from disk which
`diskTextDependencies` warns about. It does not show

* that the edit has already been applied,
* changes to what else the edit depends on (`otherChanges`), e.g. the declaration below an
  insertion, which the edit may no longer suit, or
* that a file whose text the edit changes has been created or deleted since its link was made. -/
def notShownInPreview (c : Concerns) : Concerns :=
  let isCreationOrDeletion (change : DependencyChange) : Bool :=
    match change.kind with
    | .changed _ => false
    | .created | .deleted => true
  { c with textChanges := c.textChanges.filter isCreationOrDeletion, diskTextDependencies := #[] }

/-- The changes of `c`, with one for each file: a file which has changed both in what the edit
depends on for its changes to land (`textChanges`) and in what else it depends on
(`otherChanges`) has the change to the larger part of it. -/
def dependencyChanges (c : Concerns) : Array DependencyChange :=
  c.otherChanges.foldl (init := c.textChanges) fun changes change =>
    match changes.findIdx? (·.uri == change.uri) with
    | none => changes.push change
    | some i => changes.modify i fun earlier =>
      match earlier.kind, change.kind with
      | .changed d₁, .changed d₂ => { earlier with kind := .changed (d₁ ++ d₂) }
      | _, _ => earlier

/-- The concerns of `c`, as sentences, for asking the user to confirm an edit. -/
def message (c : Concerns) : String := Id.run do
  let mut sentences := c.applied.concern?.toArray
  sentences := sentences ++ c.dependencyChanges.map (·.message)
  let files := c.diskTextDependencies
  unless files.isEmpty do
    let names := (files.map (·.toDisplayString)).toList.toOxford
    sentences := sentences.push s!"This edit ignores any unsaved changes to {names}."
  return " ".intercalate sentences.toList

end Concerns

/-- What `precheck` finds about an edit. -/
inductive Precheck where
  /-- The edit cannot be sent, since the editor cannot apply it as intended, because of `reason`
  (see `Lsp.WorkspaceEdit.unsupportedReason?`). Nothing the user does fixes this. -/
  | unsupported (reason : String)
  /-- The edit cannot be sent, since it would create the files `files` without overwriting them,
  and they already exist (see `alreadyExistingCreatedFiles`). No confirmation overrides this, but
  removing the files does. -/
  | filesAlreadyExist (files : Array Lsp.DocumentUri)
  /-- The edit can be sent, and `found` is what the user may be asked to confirm it despite first;
  it may be empty. -/
  | concerns (found : Concerns)
deriving Inhabited, BEq, Repr

/-- Checks `edit`, to be sent to an editor with capabilities `caps` from the document `doc`.

The edit is refused if the editor cannot apply it as intended (`Precheck.unsupported`), or if it
would create a file without overwriting it which already exists (`Precheck.filesAlreadyExist`).
Otherwise, its concerns are

* whether, and how, it has already been applied, as `applied` says,
* how what it depends on has changed since `baseline?` was taken, if it is given (see
  `Baseline.textChanges` and `Baseline.otherChanges`), and
* the files other than `doc` on whose existing text it depends (see `diskTextDependencies`).

Which of them the user is asked to confirm the edit despite, and whether the user has already
confirmed it, is for the caller to decide. -/
def precheck (caps : Lsp.ClientCapabilities) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit)
    (baseline? : Option Baseline) (applied : AppliedStatus) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .unsupported reason
  let existing ← alreadyExistingCreatedFiles edit.toWorkspaceEdit
  unless existing.isEmpty do return .filesAlreadyExist existing
  let textChanges ← baseline?.elim (pure #[]) (·.textChanges doc edit)
  let otherChanges ← baseline?.elim (pure #[]) (·.otherChanges doc edit)
  let diskTextDependencies := diskTextDependencies doc edit
  return .concerns { applied, textChanges, otherChanges, diskTextDependencies }

/-- Guesses why the editor did not apply `edit`, sent from the document `doc`, for when the editor
does not say (VS Code never does), and `edit` creates no file which now exists (see
`alreadyExistingCreatedFiles`). Returns `none` if there is no good guess.

* If `edit` needs confirmation, the editor asked the user to confirm it, e.g. in a preview, and
  did not apply it: whether the user declined it or applied none of its changes, no more can be
  said than that it was not applied.
* Otherwise, if `edit` changes the text of `doc`, then `doc` changed in the editor while the edit
  was being sent, so that the edit's version of it (see `Lsp.WorkspaceEdit.fillMissingVersions`) was
  out of date. -/
def guessNotAppliedReason? (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) :
    Option String :=
  if edit.needsConfirmation then some "The edit was not applied."
  else if edit.textEditedFiles.any (·.normEq doc.uri) then
    some s!"{doc.toDisplayString} changed in the editor while the edit was being applied."
  else none

end ImportGraph.Widget
