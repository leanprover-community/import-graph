/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Lean.Lsp.DocumentUri
public import ImportGraph.Lean.Lsp.WorkspaceEdit
public import Lean.Data.Lsp.Workspace
public import Lean.Server.Utils

import Lean.Elab.ErrorUtils

/-!
# Checking edits for up-to-dateness

When proposing an edit in a widget, it may go out of date if the targeted file is edited, either
manually or by another edit.

We use collections `FileRegion`s, which are open-ended `Lsp.Range`s in order to accurately capture
"the rest of the file". We also handle resource changes (creation, deletion, renaming).

We then record hashed states of the regions we depend on in
`FileStateOf (regions : Array FileRegion)`, and store the edit's dependencies and that hashed
snapshot (and location data) in `FileRecord`. Multiple file records at once are stored in
`DiskRecord`. Up to date checking compares file states before and after using `DiskRecord`s.
-/

open ImportGraph Lean Server Lean.Internal.ErrorUtils

public section

namespace ImportGraph

/--
Updates the `TextEdit`s for `doc` in `edit` that don't have a version to the version of `doc`.
-/
def Lean.Lsp.WorkspaceEdit.fillMissingVersionsFor (edit : Lean.Lsp.WorkspaceEdit)
    (doc : DocumentMeta) : Lean.Lsp.WorkspaceEdit :=
  edit.fillMissingVersions fun uri => if uri.normEq doc.uri then some doc.version else none

/-- The last component of `path`, if possible, in backticks, for use in messages. -/
def System.FilePath.toDisplayString (path : System.FilePath) : String :=
  s!"`{path.fileName.getD path.toString}`"

/-- The name of the document `uri` as a filename if possible, in backticks, for use in messages. -/
def Lean.Lsp.DocumentUri.toDisplayString (uri : Lean.Lsp.DocumentUri) : String :=
  (System.Uri.fileUriToPath? uri).elim s!"`{uri}`" (·.toDisplayString)

/-- The name of the document `doc`, in backticks, for use in messages (see
`ImportGraph.Lean.Lsp.DocumentUri.toDisplayString`). -/
def Lean.Server.DocumentMeta.toDisplayString (doc : DocumentMeta) : String :=
  doc.uri.toDisplayString

namespace Widget

/-- A possibly open-ended range within a file, using `Lsp.Position`s. -/
structure FileRegion where
  /-- Where the region starts. -/
  start : Lsp.Position
  /-- Where the region stops. If `none`, the region is interpreted as including the rest of the
  file.

  Note that recording the last position in the file may not be sufficient to represent "the rest of
  the file" in the case that the file is appended to after recording, so `none` should be used
  instead. -/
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

/-- The hash of each region's text in `text`. -/
def hashesAt (regions : Array FileRegion) (text : FileMap) : Vector UInt64 regions.size :=
  regions.toVector.map fun region => hash (region.slice text)

def minus (r cut : FileRegion) : Array FileRegion := Id.run do
  -- Whether `p` comes before the stop `stop?`, which is the end of the file if `none`.
  let before (p : Lsp.Position) (stop? : Option Lsp.Position) := stop?.all (compare p · |>.isLT)
  if cut.isEmpty || !(before cut.start r.stop? && before r.start cut.stop?) then
    return #[r]
  let mut result := #[]
  if compare r.start cut.start == .lt then
    result := result.push ⟨r.start, some cut.start⟩
  if let some stop := cut.stop? then
    if before stop r.stop? then
      result := result.push ⟨stop, r.stop?⟩
  return result

end FileRegion

end Widget

/-- Given a `textEdit`, convert it into a `FileRegion` used for dependency tracking. Note that this
does not trivially extract the range: if the range is empty, we use the whole line as a dependency
region (since otherwise we would have no text to depend on), unless it is at the top of the file,
in which case we return `none`. -/
def Lean.Lsp.TextEdit.toFileRegion? (textEdit : Lsp.TextEdit) : Option Widget.FileRegion :=
  let { start, «end» } := textEdit.range
  if start != «end» then some textEdit.range else
  if start == ⟨0, 0⟩ then none else
  some ⟨⟨start.line, 0⟩, some ⟨start.line + 1, 0⟩⟩

namespace Widget

/-- The hashed state of a file. This is either `.absent` or `.present hashes`, where `hashes` holds
the saved hashes of the `regions : Array FileRegion`. -/
inductive FileStateOf (regions : Array FileRegion) where
  /-- Records that there is no file. -/
  | absent
  /-- Records that there is a file, and `hashes` are the hashes of the `regions` of its contents,
  in corresponding order. An empty `regions` means that we only care whether the file exists or
  not. -/
  | present (hashes : Vector UInt64 regions.size)
deriving Inhabited, BEq, Repr

namespace FileStateOf

/-- The state of the regions `regions` (given that the file exists). -/
def ofText (text : FileMap) (regions : Array FileRegion) : FileStateOf regions :=
  .present (FileRegion.hashesAt regions text)

/-- The current state of the regions `regions` in the file at `path` on disk. If the file is not
found, the state is `.absent`. -/
def readDisk (path : System.FilePath) (regions : Array FileRegion) : IO (FileStateOf regions) := do
  unless ← path.pathExists do return .absent
  let bytes ← IO.FS.readBinFile path
  let some text := String.fromUTF8? bytes
    | return .present (regions.toVector.map fun _ => bytes.hash)
  -- Handle line endings the way the server does. Note that this gives us correct Lsp positions.
  return ofText (.ofString text.crlfToLf) regions

/-- Whether a file in state `now` has received text since it was in state `before`. If it was
created but is still empty, it is not considered to have received text. A file which was deleted
has not received text. -/
def receivedTextAfter {regions} (now before : FileStateOf regions) : Bool :=
  match now, before with
  | .absent, _ => false
  | _, .absent => now != ofText (FileMap.ofString "") regions
  | _, _ => now != before

/-- The array of hashes if `.present` (`none` if `.absent`). -/
def hashes? {regions} : FileStateOf regions → Option (Array UInt64)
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

/-- How the dependencies of an edit have been observed to change (see `DependencyChange`). Similar
to `FileChangeType`, but includes information for which regions of interest have changed if the
file has chaned.

Note that this is observational, so we do not use it to express renames, as renames are not
detectable from looking at the file on disk. -/
inductive DependencyChangeKind where
  | created
  | deleted
  /-- The file already existed and still does, but the text of `regions`, which the edit depends
  on, is different. Note that this should not include all regions that have actually changed,
  merely the regions of interest. (Note: `.changed #[]` is meaningless, and should not be used to
  indicate "no change".) -/
  | changed (regions : Array FileRegion)
deriving Inhabited, BEq, Repr

/-- How a file in state `before` has changed to `now`. Assumes that the file is still at the same
location (which is not encoded in `FileStateOf`). If it has not changed, returns `none`. -/
def FileStateOf.change? {regions} (before now : FileStateOf regions) :
    Option DependencyChangeKind :=
  match before, now with
  | .absent, .absent => none
  | .absent, .present _ => some .created
  | .present _, .absent => some .deleted
  | .present before, .present now => Id.run do
    let mut changes := #[]
    for region in regions, beforeHash in before, nowHash in now do
      unless beforeHash == nowHash do
        changes := changes.push region
    if changes.isEmpty then none else some (.changed changes)

def DependencyChangeKind.toFileChangeType : DependencyChangeKind → Lsp.FileChangeType
  | .created => .Created
  | .deleted => .Deleted
  | .changed _ => .Changed

/-- A file an edit depends on together with how it changed. -/
structure DependencyChange where
  uri : Lsp.DocumentUri
  kind : DependencyChangeKind
deriving Inhabited, BEq, Repr

/-- Renders an `Array FileRegion` as `line(s) ...`, or `none` if we depend on the whole file.
`regions` should be nonempty.

Note that there is an offset of 1 between `Lsp.Position`s and diagnostic line numbering, so all
lines are 1 greater than what they are in the `FileRegion`.

Note that we only report lines and not characters since we do not want to impose a
dependence on a `FileMap` that would be necessary to convert `FileRegion`'s `Lsp.Position` data to
diagnostic-style `Lean.Position`s. -/
private def linesDescription (regions : Array FileRegion) : Option String := Id.run do
  if regions.contains .whole then return none
  -- The first and last line of each region of interest.
  let spans : Array (Nat × Option Nat) := regions.filterMap fun r =>
    if r.isEmpty then none else
    some (r.start.line + 1, r.stop?.map fun stop =>
      -- Stopping at the 0'th character of `line` means that we only include the line before.
      -- This is therefore essentially `stop.line + 1 - 1`.
      if stop.character == 0 then stop.line else stop.line + 1)
  let mut merged : Array (Nat × Option Nat) := #[]
  for (first, last?) in spans.qsort (·.1 < ·.1) do
    match merged.back? with
    | some (f, some l) =>
      if first ≤ l + 1 then merged := merged.pop.push (f, last?.map (max l ·))
      else merged := merged.push (first, last?)
    | some (_, none) => continue
    | none => merged := merged.push (first, last?)
  let singular : Bool := match merged with | #[(first, some last)] => last ≤ first | _ => false
  let parts := merged.map fun
    | (first, none) => s!"{first}–end"
    | (first, some last) => if last ≤ first then s!"{first}" else s!"{first}–{last}"
  if parts.isEmpty then return "no lines" -- junk value
  return s!"line{if singular then "" else "s"} {parts.toList.toOxford}"

/-- A message of the form ``"`<file>` has been (created/deleted/changed (in line(s) ...))"``. -/
def DependencyChange.message (change : DependencyChange) : String :=
  let hasBeenChanged := match change.kind with
    | .created => "has been created"
    | .deleted => "has been deleted"
    | .changed regions => match linesDescription regions with
      | some lines => s!"has changed in {lines}"
      | none => "has changed"
  s!"{change.uri.toDisplayString} {hasBeenChanged}"

/-- An array of `FileRecord`s, possibly from different files. -/
structure DiskRecord where
  records : Array FileRecord := #[]
deriving Inhabited, BEq, Repr

namespace DiskRecord

/-- Capture a `DiskRecord` from the files and regions referred to in `regions`. -/
def record (regions : Std.TreeMap Lsp.DocumentUri (Array FileRegion)) : IO DiskRecord := do
  let records ← regions.foldlM (init := #[]) fun records uri regions => do
    let some path := System.Uri.fileUriToPath? uri | return records
    return records.push { uri, path, regions, state := ← FileStateOf.readDisk path regions }
  return { records }

def changes (record : DiskRecord) : IO (Array DependencyChange) :=
  record.records.filterMapM fun r => do
    let kind? := r.state.change? (← FileStateOf.readDisk r.path r.regions)
    return kind?.map ({ uri := r.uri, kind := · })

/-- The files of `record` which exist on disk, but have not received text since `record` was
recorded (see `FileStateOf.receivedTextAfter`). (A file that has been created but is empty has not
received text.)

This state of affairs may be of interest when e.g. a `WorkspaceEdit`'s text edit is applied in the
editor's buffer and is not yet saved to disk. -/
def filesNotReceivingText (record : DiskRecord) : IO (Array Lsp.DocumentUri) :=
  record.records.filterMapM fun r => do
    let now ← FileStateOf.readDisk r.path r.regions
    return if now == .absent || now.receivedTextAfter r.state then none else some r.uri

end DiskRecord

/-- A `WorkspaceEdit` with, potentially, some
`extraDependencies : Array (Lsp.DocumentUri × FileRegion)` which declare extra file regions which
the edit depends on. (For example, the result of `#find_home` depends on the range of the
declaration it inserts below and other dependencies.) -/
structure CheckableWorkspaceEdit extends Lsp.WorkspaceEdit where
  /-- Extra file regions considered to be dependencies of the edit (in addition to the targeted
  ranges of the edit itself, which are already taken to be dependencies). -/
  extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]
deriving Inhabited

instance : Coe Lsp.WorkspaceEdit CheckableWorkspaceEdit := ⟨({ toWorkspaceEdit := · })⟩

-- Lets e.g. `.insertTextAt ..` be used where a `CheckableWorkspaceEdit` is expected. (Its name is
-- looked up in this namespace, and only then is the result coerced.)
namespace CheckableWorkspaceEdit
export ImportGraph.Lean.Lsp.WorkspaceEdit (createFile insertTextAt)
end CheckableWorkspaceEdit

/-- A `Std.TreeMap Lsp.DocumentUri α` where the keys are assumed to be `normalize`d (this is not
enforced). Note that this means accessors should use e.g. `map[uri.normalize]?`. -/
abbrev NormalizedUriMap (α) := Std.TreeMap Lsp.DocumentUri α

private def NormalizedUriMap.addDependence (dependences : NormalizedUriMap (Array FileRegion))
    (uri : Lsp.DocumentUri) (regions : Array FileRegion) :
    NormalizedUriMap (Array FileRegion) :=
  dependences.alter uri.normalize fun d? => some (d?.getD #[] ++ regions)

/-- Exactly the existing targeted file regions themselves from an `edit`, which we consider to be
dependencies of the edit. These are the regions that would be shown in the editor preview. -/
def _root_.ImportGraph.Lean.Lsp.WorkspaceEdit.textEditRegions (edit : Lsp.WorkspaceEdit) :
    NormalizedUriMap (Array FileRegion) := Id.run do
  let mut regions : NormalizedUriMap (Array FileRegion) := ∅
  let mut created : Std.TreeSet Lsp.DocumentUri := ∅
  for change in edit.allDocumentChanges do
    match change with
    | .edit e =>
      -- We can rely on creations coming before edits (if well-formed)
      if created.contains e.textDocument.uri.normalize then continue
      for textEdit in show Array Lsp.TextEdit from e.edits do
        unless textEdit.isTrivial do
          -- Note: still add `#[]` if `textEdit.toFileRegion? = none`, since we care if it exists
          regions := regions.addDependence e.textDocument.uri textEdit.toFileRegion?.toArray
    | .create c =>
      -- With `ignoreIfExists`, the file may already exist, so later text edits may be to its text.
      -- This is ignored in the end by `FileStateOf.change?` if it is unnecessary, so it is safe to
      -- include it.
      unless c.options?.any (fun o => o.ignoreIfExists && !o.overwrite) do
        created := created.insert c.uri.normalize
    | _ => pure ()
  return regions

private def CheckableWorkspaceEdit.textDependencies (edit : CheckableWorkspaceEdit) :
    NormalizedUriMap (Array FileRegion) :=
  let textEditRegions := edit.toWorkspaceEdit.textEditRegions
  -- The parts of an extra region which the edit's text edits change are already depended on, as
  -- those regions; leaving them out keeps the rest apart from what the editor's preview shows.
  edit.extraDependencies.foldl (init := textEditRegions) fun dependences (uri, region) =>
    let cuts := textEditRegions[uri.normalize]?.getD #[]
    dependences.addDependence uri <| cuts.foldl (init := #[region]) fun pieces cut =>
      pieces.flatMap (·.minus cut)

def CheckableWorkspaceEdit.editDependencies (edit : CheckableWorkspaceEdit)
    : NormalizedUriMap (Array FileRegion) :=
  edit.allDocumentChanges.foldl (init := edit.textDependencies) fun dependences change =>
    match change with
    | .rename r => dependences.addDependence r.oldUri #[.whole] |>.addDependence r.newUri #[.whole]
    | .delete d => dependences.addDependence d.uri #[.whole]
    | .edit _ | .create _ => dependences

/-- The baseline snapshot of the current file and the disk versions of the file it depends on.
(These are asymmetric because we have access to the (possibly unsaved) editor version of the file
of a widget, but not the editor versions of other files, for which we only have the disk.) -/
structure Baseline where
  /-- The URI of the current file, recovered from the result of `(← getFileName)` during
  elaboration. This only approximates the current document's URI, so we should compare the two with
  `normEq`. This should be constructed with `Lean.Lsp.DocumentUri.approxOfFileName`. -/
  currentFileUri : Lsp.DocumentUri
  /-- The regions of the current file we depend on. -/
  currentRegions : Array FileRegion
  /-- The hashes of the regions of the current file we depend on. Note that we can check these
  against an up-to-date document in the server even if reusing the widget/elaboration results. -/
  currentHashes : Vector UInt64 currentRegions.size
  /-- The snapshot of dependencies in other files as judged from disk. -/
  disk : DiskRecord := {}
deriving Inhabited, Repr

namespace Baseline

def record (currentFileUri : Lsp.DocumentUri) (currentText : FileMap)
    (edit : CheckableWorkspaceEdit) : IO Baseline := do
  let dependencies := edit.editDependencies
  let currentRegions := dependencies[currentFileUri.normalize]?.getD #[]
  return {
    currentFileUri, currentRegions
    currentHashes := FileRegion.hashesAt currentRegions currentText
    disk := ← DiskRecord.record (dependencies.erase currentFileUri.normalize) }

/-- Given a baseline and the (new version of the) current file, compute any changes to
dependencies. This involves reading from disk. Throws if `b.currentFileUri` is not the same as
`currentFile.uri` (up to normalizing escape sequences). -/
def changes (currentFile : DocumentMeta) (b : Baseline) : IO (Array DependencyChange) := do
  unless currentFile.uri.normEq b.currentFileUri do
    throw <| .userError s!"Wrong file for computing changes from baseline: this baseline was \
      recorded in {b.currentFileUri}, not in {currentFile.uri}."
  let before := FileStateOf.present (regions := b.currentRegions) b.currentHashes
  let current? := before.change? (.ofText currentFile.text b.currentRegions)
  return (current?.map ({ uri := currentFile.uri, kind := · })).toArray ++ (← b.disk.changes)

end Baseline

/-- The files which `edit` would attempt and fail to create due to already existing (and the `edit`
not declaring that it would overwrite the file). Files without `file://` URIs are
ignored. -/
def alreadyExistingCreatedFiles (edit : Lsp.WorkspaceEdit) : IO (Array Lsp.DocumentUri) :=
  edit.exclusivelyCreatedFiles.toArray.filterM fun uri =>
    (System.Uri.fileUriToPath? uri).elim (pure false) (·.pathExists)

/-- A message of the form
``"`file₁`, `file₂`, ..., and `fileₙ` already exist(s)"``.-/
def alreadyExistingFilesMessage (files : Array Lsp.DocumentUri) : String :=
  let singular := files.size == 1
  let names := (files.map (·.toDisplayString)).toList.toOxford
  s!"{names} already exist{if singular then "s" else ""}."

def CheckableWorkspaceEdit.possiblyUnsavedFiles (currentFileUri : Lsp.DocumentUri)
    (edit : CheckableWorkspaceEdit) : Array Lsp.DocumentUri :=
  edit.textDependencies.foldl (init := #[]) fun uris uri dependence =>
    if dependence.all (·.isEmpty) || uri.normEq currentFileUri then uris else uris.push uri

/-- How an edit was applied before: `.appliedFromLink` or `.requestedAsCodeAction`. In the latter
case, we can't tell if it was successfully applied or not.

Note that this may be stored in an rpc ref (as an `Option`, `none` if the edit has not been applied
yet), so it persists until re-elaborating the command and can inform future states of an edit widget
after clicking. -/
inductive PriorApplication where
  | appliedFromLink
    /-- The edit was requested by the user as a code action (and we don't know if it succeeded). -/
  | requestedAsCodeAction
deriving Inhabited, BEq, Repr

def PriorApplication.concernMessage : PriorApplication → String
  | .appliedFromLink => "This edit has already been applied."
  | .requestedAsCodeAction => "This edit has already been requested as a code action."

/-- A list of concerns computed when about to apply an edit (e.g. when the user clicks an edit
link). -/
structure Concerns where
  /-- How the edit was applied before, if it was and that is a concern. -/
  priorApplication? : Option PriorApplication := none
  /-- How dependencies have changed. -/
  dependencyChanges : Array DependencyChange := #[]
  /-- Files we depend on the disk text of which might (also) be open in an editor's buffer and
  might be unsaved. (The edit applies to the latter, not the disk, but the dependencies are
  computed from disk.) -/
  possiblyUnsavedFiles : Array Lsp.DocumentUri := #[]
deriving Inhabited, BEq, Repr

/-- When to interactively confirm within a widget by creating messages and buttons `[apply anyway]`
and `[cancel]` after the link text.

Note that this is **unrelated** to confirming in the editor preview, and therefore unrelated to
certain other notions of "confirmation" at play here, such as whether a workspace edit
`needsConfirmation`. -/
structure ConfirmConfig where
  ifAlreadyApplied : Bool := true
  ifDependenciesChanged : Bool := true
  /-- Confirm if the edits depend on text that could be modified in an editor buffer by the user
  (which we cannot determine). This includes normal text edits to "body" regions of a file, but
  excludes cases such as insertions at the top of the file and creations of a new file. -/
  ifDependsOnPossiblyUnsavedFiles : Bool := false
deriving Inhabited, BEq, Repr

namespace Concerns

def isEmpty (c : Concerns) : Bool :=
  c.priorApplication?.isNone && c.dependencyChanges.isEmpty && c.possiblyUnsavedFiles.isEmpty

/-- Only retain concerns of interest specified in `ConfirmConfig`, otherwise clearing the field. -/
def filter (c : Concerns) (cfg : ConfirmConfig) : Concerns where
  priorApplication? := if cfg.ifAlreadyApplied then c.priorApplication? else none
  dependencyChanges := if cfg.ifDependenciesChanged then c.dependencyChanges else #[]
  possiblyUnsavedFiles :=
    if cfg.ifDependsOnPossiblyUnsavedFiles then c.possiblyUnsavedFiles else #[]

/-- Concerns that would not appear in an editor preview confirmation, and therefore are eligible to
be shown in an interactive widget message confirmation. -/
def notShownInPreview (c : Concerns) (edit : CheckableWorkspaceEdit) : Concerns :=
  -- The editor's preview shows the regions which the edit's text edits change.
  let shown := edit.toWorkspaceEdit.textEditRegions
  let notShown (change : DependencyChange) : Option DependencyChange :=
    match change.kind with
    -- Creations and deletions are not shown in the editor preview.
    | .created | .deleted => some change
    | .changed regions =>
      let shown := shown[change.uri.normalize]?.getD #[]
      let hidden := regions.filter (!shown.contains ·)
      if hidden.isEmpty then none else some { change with kind := .changed hidden }
  { c with
    dependencyChanges := c.dependencyChanges.filterMap notShown
    -- The preview shows the buffers of the files the edit changes, but not of the files it only
    -- relies on (through `extraDependencies`).
    possiblyUnsavedFiles := c.possiblyUnsavedFiles.filter (!shown.contains ·.normalize) }

def message (c : Concerns) : String := Id.run do
  let mut sentences := (c.priorApplication?.map (·.concernMessage)).toArray
  sentences := sentences ++ c.dependencyChanges.map (s!"{·.message} since this link was made.")
  let files := c.possiblyUnsavedFiles
  unless files.isEmpty do
    let names := (files.map (·.toDisplayString)).toList.toOxford
    sentences := sentences.push s!"This edit ignores any unsaved changes to {names}."
  return " ".intercalate sentences.toList

end Concerns

/-- The result of checking whether an edit can be sent and applied. If it can, returns `.concerns`,
which can be processed according to a separate `ConfirmConfig` to determine whether they should be
considered blocking or not. -/
inductive Precheck where
  /-- The edit cannot be sent because it is not supported by the client. -/
  | unsupported (reason : String)
  /-- The edit cannot be sent, since it would try to create the files `files` (without overwriting
  them), but they already exist (see `alreadyExistingCreatedFiles`). -/
  | filesAlreadyExist (files : Array Lsp.DocumentUri)
  /-- All potential concerns (which may be empty). Whether the edit can still be sent depends on
  whether the concerns are deemed blocking; this information is given in `ConfirmConfig`.  -/
  | concerns (found : Concerns)
deriving Inhabited, BEq, Repr

/-- Check whether an edit can be sent. -/
def CheckableWorkspaceEdit.precheck (caps : Lsp.ClientCapabilities) (currentFile : DocumentMeta)
    (edit : CheckableWorkspaceEdit) (baseline? : Option Baseline)
    (priorApplication? : Option PriorApplication) (needsApplyEdit : Bool) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps needsApplyEdit then
    return .unsupported reason
  let existing ← alreadyExistingCreatedFiles edit.toWorkspaceEdit
  unless existing.isEmpty do
    return .filesAlreadyExist existing
  let dependencyChanges ← baseline?.elim (pure #[]) (·.changes currentFile)
  let possiblyUnsavedFiles := edit.possiblyUnsavedFiles currentFile.uri
  return .concerns { priorApplication?, dependencyChanges, possiblyUnsavedFiles }

end ImportGraph.Widget
