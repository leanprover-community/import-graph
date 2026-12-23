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

end FileRegion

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
deriving Inhabited, BEq, Repr

/-- When to interactively confirm within a widget by creating messages and buttons `[apply anyway]`
and `[cancel]` after the link text.

Note that this is **unrelated** to confirming in the editor preview, and therefore unrelated to
certain other notions of "confirmation" at play here, such as whether a workspace edit
`needsConfirmation`. -/
structure ConfirmConfig where
  ifAlreadyApplied : Bool := true
deriving Inhabited, BEq, Repr

namespace Concerns

def isEmpty (c : Concerns) : Bool :=
  c.priorApplication?.isNone

/-- Only retain concerns of interest specified in `ConfirmConfig`, otherwise clearing the field. -/
def filter (c : Concerns) (cfg : ConfirmConfig) : Concerns where
  priorApplication? := if cfg.ifAlreadyApplied then c.priorApplication? else none

def message (c : Concerns) : String :=
  c.priorApplication?.elim "" (·.concernMessage)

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
def precheck (caps : Lsp.ClientCapabilities) (edit : Lsp.WorkspaceEdit)
    (priorApplication? : Option PriorApplication) (needsApplyEdit : Bool) : IO Precheck := do
  if let some reason := edit.unsupportedReason? caps needsApplyEdit then
    return .unsupported reason
  let existing ← alreadyExistingCreatedFiles edit
  unless existing.isEmpty do
    return .filesAlreadyExist existing
  return .concerns { priorApplication? }

end ImportGraph.Widget
