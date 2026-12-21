module

public meta import ImportGraph.Widget.EditLink.Check
public meta import ImportGraphTest.Lean.Lsp.WorkspaceEdit
public meta import Lean.Elab.Command

open ImportGraph Widget Lean Server Lsp Elab Command

/-!
The tests which read or write files do so with `run_cmd`, in a temporary directory.
-/

/-! ## Guessing why an edit was not applied -/

/-- The document with URI `uri` and text `text`, as the server sees it. -/
meta def docAt (uri : DocumentUri) (text : String := "") : DocumentMeta :=
  { (default : DocumentMeta) with uri, text := FileMap.ofString text }

/-- A current document which none of the edits below touch, unless they say so. -/
meta def elsewhere : DocumentMeta :=
  docAt "file:///nonexistent/Elsewhere.lean"

/-- info: `Check.lean` already exists. -/
#guard_msgs in run_cmd do
  let path ← IO.FS.realPath (← getFileName)
  let existing ← alreadyExistingCreatedFiles (.createFile (System.Uri.pathToUri path) "")
  logInfo (alreadyExistingFilesMessage existing)

/-- info: some "The edit was not applied." -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere confirmedCreate

/-- info: none -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere (.createFile "file:///nonexistent/a.txt" "")

-- An edit to the text of the current document which was not applied was out of date.
/-- info: some "`Elsewhere.lean` changed in the editor while the edit was being applied." -/
#guard_msgs in #eval
  guessNotAppliedReason? elsewhere
    (.insertTextAt "file:///nonexistent/Elsewhere.lean" ⟨0, 0⟩ "x")

-- A document without a `file://` URI is recognized by its URI.
/-- info: some "`untitled:Untitled-1` changed in the editor while the edit was being applied." -/
#guard_msgs in #eval
  guessNotAppliedReason? (docAt "untitled:Untitled-1")
    (.insertTextAt "untitled:Untitled-1" ⟨0, 0⟩ "x")

/-! ## Files on disk -/

/-- Runs `k` in a new temporary directory with just a file `old.txt` in it, which is removed
afterwards. -/
meta def withScratchDir (k : System.FilePath → CommandElabM Unit) : CommandElabM Unit :=
  IO.FS.withTempDir fun dir => do
    IO.FS.writeFile (dir / "old.txt") "old\n"
    k dir

/-- `Doc.lean` in `dir`, as the current document with text `text`. -/
meta def docWith (text : String) (dir : System.FilePath) : DocumentMeta :=
  docAt (System.Uri.pathToUri (dir / "Doc.lean")) text

/-- An edit replacing the first line of the file at `uri`. -/
meta def replaceFirstLineAt (uri : DocumentUri) : WorkspaceEdit where
  documentChanges? := some #[.edit {
    textDocument := { uri, version? := none }
    edits := #[{ range := ⟨⟨0, 0⟩, ⟨1, 0⟩⟩, newText := "replaced\n" }] }]

/-- An edit replacing the first line of `file` in `dir`. -/
meta def replaceFirstLine (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  replaceFirstLineAt (System.Uri.pathToUri (dir / file))

/-! ## File regions -/

-- A region is read at the same positions in any text, past the end of which is the end.
/-- info: #["b\n", "d\ne\n", "a\nb\nc\nd\ne\n", "", "c\nd\ne\n"] -/
#guard_msgs in #eval
  let text := FileMap.ofString "a\nb\nc\nd\ne\n"
  #[⟨⟨1, 0⟩, some ⟨2, 0⟩⟩, ⟨⟨3, 0⟩, none⟩, .upTo ⟨9, 0⟩, ⟨⟨3, 4⟩, some ⟨3, 4⟩⟩,
    (⟨⟨2, 0⟩, some ⟨7, 0⟩⟩ : FileRegion)].map (·.slice text |>.copy)

-- A range is the region between its positions.
/--
info: { start := { line := 1, character := 0 }, stop? := some { line := 2, character := 3 } }
-/
#guard_msgs in #eval ((⟨⟨1, 0⟩, ⟨2, 3⟩⟩ : Lsp.Range) : FileRegion)

/-! ## Unsaved changes -/

/-- Logs the files among `old.txt` and `new.txt` in a scratch directory (see `withScratchDir`) which
exist on disk and have not received text after `change`, counting `new.txt`, which does not exist
before, if it is empty. -/
meta def notReceivingTextAfter (change : System.FilePath → IO Unit) : CommandElabM Unit :=
    withScratchDir fun dir => do
  let snapshot ← DiskRecord.take <| Std.TreeMap.ofList <|
    ["old.txt", "new.txt"].map fun (file : String) =>
      (System.Uri.pathToUri (dir / file), #[FileRegion.whole])
  change dir
  let files := (← snapshot.filesNotReceivingText).filterMap fun uri =>
    (System.Uri.fileUriToPath? uri).bind (·.fileName)
  logInfo (repr files)

/-- info: #["old.txt"] -/
#guard_msgs in run_cmd notReceivingTextAfter fun _ => pure ()

/-- info: #[] -/
#guard_msgs in
run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "old.txt") "changed\n"

/-- info: #[] -/
#guard_msgs in run_cmd notReceivingTextAfter fun dir => IO.FS.removeFile (dir / "old.txt")

/-- info: #["new.txt", "old.txt"] -/
#guard_msgs in run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "new.txt") ""

/-- info: #["old.txt"] -/
#guard_msgs in
run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "new.txt") "created\n"

/-! ## Deciding whether to send an edit -/

/-- In a scratch directory `dir` (see `withScratchDir`), runs `change dir`, prechecks `edit dir`,
and logs whether it is refused, and otherwise what the user would be asked to confirm, as
`confirmCfg` selects. -/
meta def precheckAfter (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ())
    (status : AppliedStatus := .notApplied) (confirmCfg : ConfirmConfig := {}) :
    CommandElabM Unit := withScratchDir fun dir => do
  change dir
  logInfo <| match ← precheck vscodeCaps (edit dir) status with
    | .unsupported reason => s!"unsupported: {reason}"
    | .filesAlreadyExist files => s!"files already exist: {alreadyExistingFilesMessage files}"
    | .concerns found =>
      let toConfirm := found.filter confirmCfg
      if toConfirm.isEmpty then "nothing to ask" else s!"asks: {toConfirm.message}"

meta def createIn (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .createFile (System.Uri.pathToUri (dir / file)) "created\n"

/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckAfter (createIn "new.txt")

/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckAfter (replaceFirstLine "old.txt")

-- An edit applied before needs confirmation to be applied again.
/-- info: asks: This edit has already been applied. -/
#guard_msgs in run_cmd precheckAfter (replaceFirstLine "old.txt") (status := .applied)

/-- info: nothing to ask -/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (status := .applied)
    (confirmCfg := { ifAlreadyApplied := false })

-- The server is not told whether the editor applied an edit chosen as a code action.
/-- info: asks: This edit has already been requested as a code action. -/
#guard_msgs in run_cmd precheckAfter (replaceFirstLine "old.txt") (status := .requestedAsCodeAction)

-- Nothing lets an edit overwrite a file.
/-- info: files already exist: `new.txt` already exists. -/
#guard_msgs in run_cmd
  precheckAfter (createIn "new.txt") fun dir =>
    IO.FS.writeFile (dir / "new.txt") "new\n"
