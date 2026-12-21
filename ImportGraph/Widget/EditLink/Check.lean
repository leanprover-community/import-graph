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

end Widget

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
def receivedTextAfter {regions} (after before : FileStateOf regions) : Bool :=
  match after, before with
  | .absent, _ => false
  | _, .absent => after != ofText (FileMap.ofString "") regions
  | _, _ => after != before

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

/-- How the dependencies of an edit have changed (see `DependencyChange`). -/
inductive DependencyChangeKind where
  | created
  | deleted
  /-- The file already existed and still does, but the text of `regions`, which the edit depends
  on, is different. -/
  | changed (regions : Array FileRegion)
deriving Inhabited, BEq, Repr

def DependencyChangeKind.toFileChangeType : DependencyChangeKind → Lsp.FileChangeType
  | .created => .Created
  | .deleted => .Deleted
  | .changed _ => .Changed

/-- A file an edit depends on together with how it changed. -/
structure DependencyChange where
  uri : Lsp.DocumentUri
  kind : DependencyChangeKind
deriving Inhabited, BEq, Repr

/-- Note that we do not provide a more granular report since we do not want to impose the necessary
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

def DependencyChange.message (change : DependencyChange) : String :=
  let what := match change.kind with
    | .created => "has been created"
    | .deleted => "has been deleted"
    | .changed regions => match linesDescription regions with
      | some lines => s!"has changed in {lines}"
      | none => "has changed"
  s!"{change.uri.toDisplayString} {what} since this link was made."

structure DiskRecord where
  records : Array FileRecord := #[]
deriving Inhabited, BEq, Repr

namespace DiskRecord

def take (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion)) : IO DiskRecord := do
  let records ← dependences.foldlM (init := #[]) fun records uri regions => do
    let some path := System.Uri.fileUriToPath? uri | return records
    return records.push { uri, path, regions, state := ← FileStateOf.readDisk path regions }
  return { records }

def changes (s : DiskRecord) : IO (Array DependencyChange) :=
  s.records.filterMapM fun r => do
    let now ← FileStateOf.readDisk r.path r.regions
    if now == r.state then return none
    let kind := match r.state, now with
      | .absent, _ => .created
      | _, .absent => .deleted
      | .present before, .present after =>
        .changed <| (r.regions.toVector.zip (before.zip after)).toArray.filterMap
          fun (region, before, after) => if before == after then none else some region
    return some { uri := r.uri, kind }

/-- The files of `s` which exist on disk, but have not received text since the snapshot `s` was
taken (see `FileStateOf.receivedTextAfter`). (A file that has been created but is empty has not
received text.)

This state of affairs may be of interest when e.g. a `WorkspaceEdit`'s text edit is applied in the
editor's buffer and is not yet saved to disk. -/
def filesNotReceivingText (s : DiskRecord) : IO (Array Lsp.DocumentUri) :=
  s.records.filterMapM fun r => do
    let now ← FileStateOf.readDisk r.path r.regions
    return if now == .absent || now.receivedTextAfter r.state then none else some r.uri

end DiskRecord

structure CheckableWorkspaceEdit extends Lsp.WorkspaceEdit where
  extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]

instance : Coe Lsp.WorkspaceEdit CheckableWorkspaceEdit := ⟨({ toWorkspaceEdit := · })⟩

/-- A `Std.TreeMap Lsp.DocumentUri α` where the keys are assumed to be `normalize`d (this is not
enforced). Note that this means accessors should use e.g. `map[uri.normalize]?`. -/
abbrev NormalizedUriMap (α) := Std.TreeMap Lsp.DocumentUri α

private def addDependence (dependences : NormalizedUriMap (Array FileRegion))
    (uri : Lsp.DocumentUri) (dependence : Array FileRegion) :
    NormalizedUriMap (Array FileRegion) :=
  dependences.alter uri.normalize fun d? => some (d?.getD #[] ++ dependence)

/-- The regions of the existing text of each file which the text edits of `edit` replace, or the
lines they insert into (see `Lean.Lsp.TextEdit.toFileRegion?`). Text edits to a file which `edit`
has created by then, without `ignoreIfExists` (or with `overwrite`), are left out. -/
private def textEditRegions (edit : Lsp.WorkspaceEdit) :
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
          regions := addDependence regions e.textDocument.uri textEdit.toFileRegion?.toArray
    | .create c =>
      -- With `ignoreIfExists`, the file may already exist, so later text edits may be to its text.
      unless c.options?.any (fun o => o.ignoreIfExists && !o.overwrite) do
        created := created.insert c.uri.normalize
    | _ => pure ()
  return regions

/-- `textEditRegions edit` together with what `edit.extraDependencies` names. -/
private def textDependencies (edit : CheckableWorkspaceEdit) :
    NormalizedUriMap (Array FileRegion) :=
  edit.extraDependencies.foldl (init := textEditRegions edit.toWorkspaceEdit)
    fun dependences (uri, region) => addDependence dependences uri #[region]

def editDependencies (edit : CheckableWorkspaceEdit) : NormalizedUriMap (Array FileRegion) :=
  edit.allDocumentChanges.foldl (init := textDependencies edit) fun dependences change =>
    match change with
    | .rename r => addDependence (addDependence dependences r.oldUri #[.whole]) r.newUri #[.whole]
    | .delete d => addDependence dependences d.uri #[.whole]
    | .edit _ | .create _ => dependences

structure Baseline where
  currentFileMap : FileMap
  disk : DiskRecord := {}
deriving Inhabited

namespace Baseline

def take (currentFileMap : FileMap) (edit : CheckableWorkspaceEdit) : IO Baseline :=
  return {
    currentFileMap
    disk := ← DiskRecord.take (editDependencies edit) }

def changes (b : Baseline) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    IO (Array DependencyChange) := do
  let documentChange? : Option DependencyChange := do
    let dependence ← (editDependencies edit)[doc.uri.normalize]?
    let changed := dependence.filter fun region =>
      region.slice b.currentFileMap != region.slice doc.text
    guard !changed.isEmpty
    return { uri := doc.uri, kind := .changed changed }
  let others : DiskRecord := { records := b.disk.records.filter (!·.uri.normEq doc.uri) }
  return documentChange?.toArray ++ (← others.changes)

end Baseline

/-- The files which `edit` would attempt and fail to create due to already existing (and the `edit`
not declaring that it would overwrite the file). Files without `file://` URIs are
ignored. -/
def alreadyExistingCreatedFiles (edit : Lsp.WorkspaceEdit) : IO (Array Lsp.DocumentUri) :=
  edit.exclusivelyCreatedFiles.toArray.filterM fun uri =>
    (System.Uri.fileUriToPath? uri).elim (pure false) (·.pathExists)

def alreadyExistingFilesMessage (files : Array Lsp.DocumentUri) : String :=
  let names := (files.map (·.toDisplayString)).toList.toOxford
  s!"{names} already exist{if files.size == 1 then "s" else ""}."

def diskTextDependencies (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    Array Lsp.DocumentUri :=
  (textDependencies edit).foldl (init := #[]) fun uris uri dependence =>
    if dependence.all (·.isEmpty) || uri.normEq doc.uri then uris else uris.push uri

inductive AppliedStatus where
  | notApplied
  | applied
  | requestedAsCodeAction
deriving Inhabited, BEq, Repr

def AppliedStatus.concern? : AppliedStatus → Option String
  | .notApplied => none
  | .applied => "This edit has already been applied."
  | .requestedAsCodeAction => "This edit has already been requested as a code action."

structure Concerns where
  applied : AppliedStatus := .notApplied
  dependencyChanges : Array DependencyChange := #[]
  diskTextDependencies : Array Lsp.DocumentUri := #[]
deriving Inhabited, BEq, Repr

structure ConfirmConfig where
  ifAlreadyApplied : Bool := true
  ifDependenciesChanged : Bool := true
  ifDependsOnDiskText : Bool := true
deriving Inhabited, BEq, Repr

namespace Concerns

def isEmpty (c : Concerns) : Bool :=
  c.applied == .notApplied && c.dependencyChanges.isEmpty && c.diskTextDependencies.isEmpty

def filter (c : Concerns) (cfg : ConfirmConfig) : Concerns where
  applied := if cfg.ifAlreadyApplied then c.applied else .notApplied
  dependencyChanges := if cfg.ifDependenciesChanged then c.dependencyChanges else #[]
  diskTextDependencies :=
    if cfg.ifDependsOnDiskText then c.diskTextDependencies else #[]

def notShownInPreview (c : Concerns) (edit : CheckableWorkspaceEdit) : Concerns :=
  -- The editor's preview shows the regions which the edit's text edits change.
  let shown := textEditRegions edit.toWorkspaceEdit
  let notShown (change : DependencyChange) : Option DependencyChange :=
    match change.kind with
    | .created | .deleted => some change
    | .changed regions =>
      let shown := shown[change.uri.normalize]?.getD #[]
      let hidden := regions.filter (!shown.contains ·)
      if hidden.isEmpty then none else some { change with kind := .changed hidden }
  { c with
    dependencyChanges := c.dependencyChanges.filterMap notShown
    diskTextDependencies := #[] }

def message (c : Concerns) : String := Id.run do
  let mut sentences := c.applied.concern?.toArray
  sentences := sentences ++ c.dependencyChanges.map (·.message)
  let files := c.diskTextDependencies
  unless files.isEmpty do
    let names := (files.map (·.toDisplayString)).toList.toOxford
    sentences := sentences.push s!"This edit ignores any unsaved changes to {names}."
  return " ".intercalate sentences.toList

end Concerns

inductive Precheck where
  | unsupported (reason : String)
  /-- The edit cannot be sent, since it would create the files `files` without overwriting them,
  and they already exist (see `alreadyExistingCreatedFiles`). No confirmation overrides this, but
  removing the files does. -/
  | filesAlreadyExist (files : Array Lsp.DocumentUri)
  | concerns (found : Concerns)
deriving Inhabited, BEq, Repr

def precheck (caps : Lsp.ClientCapabilities) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit)
    (baseline? : Option Baseline) (applied : AppliedStatus) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps then return .unsupported reason
  let existing ← alreadyExistingCreatedFiles edit.toWorkspaceEdit
  unless existing.isEmpty do return .filesAlreadyExist existing
  let dependencyChanges ← baseline?.elim (pure #[]) (·.changes doc edit)
  let diskTextDependencies := diskTextDependencies doc edit
  return .concerns { applied, dependencyChanges, diskTextDependencies }

def guessNotAppliedReason? (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) :
    Option String :=
  if edit.needsConfirmation then some "The edit was not applied."
  else if edit.textEditedFiles.any (·.normEq doc.uri) then
    some s!"{doc.toDisplayString} changed in the editor while the edit was being applied."
  else none

end ImportGraph.Widget
