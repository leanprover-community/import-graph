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

structure FileSnapshot where
  records : Array FileRecord := #[]
deriving Inhabited, BEq, Repr

namespace FileSnapshot

def take (dependences : Std.TreeMap Lsp.DocumentUri (Array FileRegion)) : IO FileSnapshot := do
  let records ← dependences.foldlM (init := #[]) fun records uri regions => do
    let some path := System.Uri.fileUriToPath? uri | return records
    return records.push { uri, path, regions, state := ← FileStateOf.readDisk path regions }
  return { records }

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
    return some { uri := r.uri, kind }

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

private def addDependences (dependences : NormalizedUriMap (Array FileRegion))
    (extra : Array (Lsp.DocumentUri × FileRegion)) :
    NormalizedUriMap (Array FileRegion) :=
  extra.foldl (init := dependences) fun dependences (uri, region) =>
    addDependence dependences uri #[region]

def textDependencies (edit : Lsp.WorkspaceEdit) : NormalizedUriMap (Array FileRegion) :=
  let (dependences, _) := edit.allDocumentChanges.foldl
    (init := ((∅ : NormalizedUriMap (Array FileRegion)), (∅ : Std.TreeSet Lsp.DocumentUri)))
    fun (dependences, created) change =>
      match change with
      | .edit e =>
        if created.contains e.textDocument.uri.normalize then (dependences, created) else
        let dependences := e.edits.foldl (init := dependences) fun dependences textEdit =>
          if textEdit.isTrivial then dependences else
          addDependence dependences e.textDocument.uri textEdit.toFileRegion?.toArray
        (dependences, created)
      | .create c =>
        if c.options?.any (fun o => o.ignoreIfExists && !o.overwrite) then (dependences, created)
        else (dependences, created.insert c.uri.normalize)
      | _ => (dependences, created)
  dependences

def otherDependencies (edit : CheckableWorkspaceEdit) :
    NormalizedUriMap (Array FileRegion) :=
  let dependences := addDependences ∅ edit.extraDependencies
  edit.allDocumentChanges.foldl (init := dependences) fun dependences change =>
    match change with
    | .edit _ | .create _ => dependences
    | .rename r => addDependence (addDependence dependences r.oldUri #[.whole]) r.newUri #[.whole]
    | .delete d => addDependence dependences d.uri #[.whole]

def editDependencies (edit : CheckableWorkspaceEdit) :
    NormalizedUriMap (Array FileRegion) :=
  (otherDependencies edit).foldl (init := textDependencies edit.toWorkspaceEdit) addDependence

structure Baseline where
  document : FileMap
  textDisk : FileSnapshot := {}
  otherDisk : FileSnapshot := {}
deriving Inhabited

namespace Baseline

def take (document : FileMap) (edit : CheckableWorkspaceEdit) : IO Baseline :=
  return {
    document
    textDisk := ← FileSnapshot.take (textDependencies edit.toWorkspaceEdit)
    otherDisk := ← FileSnapshot.take (otherDependencies edit) }

private def changesIn (b : Baseline) (disk : FileSnapshot)
    (dependences : NormalizedUriMap (Array FileRegion)) (doc : DocumentMeta) :
    IO (Array DependencyChange) := do
  let documentChange? : Option DependencyChange := do
    let dependence ← dependences[doc.uri.normalize]?
    let changed := dependence.filter fun region =>
      region.slice b.document != region.slice doc.text
    guard !changed.isEmpty
    return { uri := doc.uri, kind := .changed changed }
  let others : FileSnapshot := { records := disk.records.filter (!·.uri.normEq doc.uri) }
  return documentChange?.toArray ++ (← others.changes)

def textChanges (b : Baseline) (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    IO (Array DependencyChange) :=
  b.changesIn b.textDisk (textDependencies edit.toWorkspaceEdit) doc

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

def alreadyExistingFilesMessage (files : Array Lsp.DocumentUri) : String :=
  let names := (files.map (·.toDisplayString)).toList.toOxford
  s!"{names} already exist{if files.size == 1 then "s" else ""}."

def diskTextDependencies (doc : DocumentMeta) (edit : CheckableWorkspaceEdit) :
    Array Lsp.DocumentUri :=
  let dependences := addDependences (textDependencies edit.toWorkspaceEdit) edit.extraDependencies
  dependences.foldl (init := #[]) fun uris uri dependence =>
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
  textChanges : Array DependencyChange := #[]
  otherChanges : Array DependencyChange := #[]
  diskTextDependencies : Array Lsp.DocumentUri := #[]
deriving Inhabited, BEq, Repr

structure ConfirmConfig where
  ifAlreadyApplied : Bool := true
  ifDependenciesChanged : Bool := true
  ifDependsOnDiskText : Bool := true
deriving Inhabited, BEq, Repr

namespace Concerns

def isEmpty (c : Concerns) : Bool :=
  c.applied == .notApplied && c.textChanges.isEmpty && c.otherChanges.isEmpty &&
    c.diskTextDependencies.isEmpty

def filter (c : Concerns) (cfg : ConfirmConfig) : Concerns where
  applied := if cfg.ifAlreadyApplied then c.applied else .notApplied
  textChanges := if cfg.ifDependenciesChanged then c.textChanges else #[]
  otherChanges := if cfg.ifDependenciesChanged then c.otherChanges else #[]
  diskTextDependencies :=
    if cfg.ifDependsOnDiskText then c.diskTextDependencies else #[]

def notShownInPreview (c : Concerns) : Concerns :=
  let isCreationOrDeletion (change : DependencyChange) : Bool :=
    match change.kind with
    | .changed _ => false
    | .created | .deleted => true
  { c with textChanges := c.textChanges.filter isCreationOrDeletion, diskTextDependencies := #[] }

def dependencyChanges (c : Concerns) : Array DependencyChange :=
  c.otherChanges.foldl (init := c.textChanges) fun changes change =>
    match changes.findIdx? (·.uri.normEq change.uri) with
    | none => changes.push change
    | some i => changes.modify i fun earlier =>
      match earlier.kind, change.kind with
      | .changed d₁, .changed d₂ => { earlier with kind := .changed (d₁ ++ d₂) }
      | _, _ => earlier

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
  let textChanges ← baseline?.elim (pure #[]) (·.textChanges doc edit)
  let otherChanges ← baseline?.elim (pure #[]) (·.otherChanges doc edit)
  let diskTextDependencies := diskTextDependencies doc edit
  return .concerns { applied, textChanges, otherChanges, diskTextDependencies }

def guessNotAppliedReason? (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit) :
    Option String :=
  if edit.needsConfirmation then some "The edit was not applied."
  else if edit.textEditedFiles.any (·.normEq doc.uri) then
    some s!"{doc.toDisplayString} changed in the editor while the edit was being applied."
  else none

end ImportGraph.Widget
