module

public meta import ImportGraph.Widget.EditLink.Check
public meta import ImportGraphTest.Lean.Lsp.WorkspaceEdit
public meta import Lean.Elab.Command

open ImportGraph Widget Lean Lsp

/-! ## Guessing why an edit was not applied -/

/-- The URI of this file, which exists. -/
meta def thisFile : IO DocumentUri := do
  return System.Uri.pathToUri <|
    (← IO.currentDir) / "ImportGraphTest" / "Widget" / "EditLink" / "Check.lean"

/-- A current document which none of the edits below touch, unless they say so. -/
meta def elsewhere : CurrentDocument := { path := "/nonexistent/Elsewhere.lean", text := "" }

/-- info: some "`Check.lean` already exists." -/
#guard_msgs in #eval do guessNotAppliedReason? elsewhere (.createFile (← thisFile) "")

-- An existing file takes precedence over confirmation.
/-- info: some "`Check.lean` already exists." -/
#guard_msgs in #eval do
  guessNotAppliedReason? elsewhere
    ((WorkspaceEdit.createFile (← thisFile) "").requireConfirmation "")

/-- info: some "The edit was cancelled." -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere confirmedCreate

/-- info: none -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere (.createFile "file:///nonexistent/a.txt" "")

-- An edit to the text of the current document which was not applied was out of date.
/-- info: some "`Elsewhere.lean` changed in the editor while the edit was being applied." -/
#guard_msgs in #eval
  guessNotAppliedReason? elsewhere (.insertText "file:///nonexistent/Elsewhere.lean" ⟨0, 0⟩ "x")

/-! ## Files whose unsaved changes cannot be seen -/

-- Neither created by the edit, nor the current document.
/-- info: #["/c.txt"] -/
#guard_msgs in #eval (unseenFiles elsewhere mixedEdit).map toString

/-- info: #[] -/
#guard_msgs in #eval unseenFiles { path := "/c.txt", text := "" } mixedEdit

/-! ## Snapshots of files -/

/-- An empty scratch directory for these tests, with a file `old.txt` in it. -/
meta def scratchDir : IO System.FilePath := do
  let dir := (← IO.currentDir) / ".lake" / "edit-link-test"
  if ← dir.pathExists then IO.FS.removeDirAll dir
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "old.txt") "old\n"
  return dir

/-- Takes a snapshot of the files which `edit dir` touches as seen from `before dir`, runs
`change dir`, and returns how they have changed as seen from `after dir`. -/
meta def changeReasons (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ())
    (before after : System.FilePath → CurrentDocument := fun _ => elsewhere) :
    IO (Array String) := do
  let dir ← scratchDir
  let snapshot ← FileSnapshot.take (before dir) (filePaths (edit dir).touchedFiles)
  change dir
  snapshot.changeReasons (after dir)

meta def insertInto (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .insertText (System.Uri.pathToUri (dir / file)) ⟨0, 0⟩ "inserted\n"

/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt")

-- Rewriting a file with the same contents does not count as a change.
/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "old\n"

-- Nor does changing its line endings.
/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "old\r\n"

/-- info: #["`old.txt` has changed since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: #["`old.txt` has been deleted since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") fun dir =>
  IO.FS.removeFile (dir / "old.txt")

/-- info: #["`new.txt` has been created since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "new.txt") fun dir =>
  IO.FS.writeFile (dir / "new.txt") "new\n"

-- Files without `file://` URIs are not in the snapshot.
/-- info: #[] -/
#guard_msgs in
#eval changeReasons (fun _ => .insertText "untitled:Untitled-1" ⟨0, 0⟩ "")

/-- `Doc.lean` in `dir`, as the current document with text `text`. -/
meta def docWith (text : String) (dir : System.FilePath) : CurrentDocument :=
  { path := dir / "Doc.lean", text }

-- The current document is read from the server's copy, not from disk: here, there is no file.
/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "Doc.lean")
  (before := docWith "a\n") (after := docWith "a\n")

/-- info: #["`Doc.lean` has changed since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "Doc.lean")
  (before := docWith "a\n") (after := docWith "b\n")

-- A file which is the current document at one moment but not the other is compared by contents.
/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") (after := fun dir =>
  { path := dir / "old.txt", text := "old\n" })

/-- info: #["`old.txt` has changed since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") (after := fun dir =>
  { path := dir / "old.txt", text := "unsaved\n" })

/-- info: #[] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") (after := fun _ => elsewhere)
  (before := fun dir => { path := dir / "old.txt", text := "old\n" })

/-- info: #["`old.txt` has changed since this link was made."] -/
#guard_msgs in #eval changeReasons (insertInto "old.txt") (after := fun _ => elsewhere)
  (before := fun dir => { path := dir / "old.txt", text := "unsaved\n" })

/-! ## Unsaved changes -/

/-- The files among `old.txt` and `new.txt` which have not changed on disk after `change`, counting
`new.txt`, which does not exist before, as unchanged if it is empty. -/
meta def unchangedAfter (change : System.FilePath → IO Unit) : IO (Array String) := do
  let dir ← scratchDir
  let snapshot ← FileSnapshot.take elsewhere #[dir / "old.txt", dir / "new.txt"]
  change dir
  return (← snapshot.unchangedFiles elsewhere).filterMap (·.fileName)

/-- info: #["old.txt", "new.txt"] -/
#guard_msgs in #eval unchangedAfter fun _ => pure ()

/-- info: #["new.txt"] -/
#guard_msgs in #eval unchangedAfter fun dir => IO.FS.writeFile (dir / "old.txt") "changed\n"

/-- info: #["old.txt", "new.txt"] -/
#guard_msgs in #eval unchangedAfter fun dir => IO.FS.writeFile (dir / "new.txt") ""

/-- info: #["old.txt"] -/
#guard_msgs in #eval unchangedAfter fun dir => IO.FS.writeFile (dir / "new.txt") "created\n"

/-! ## Deciding whether to send an edit -/

/-- Takes a snapshot of the files which `edit dir` touches as seen from `doc dir`, runs
`change dir`, and decides whether to send the edit. -/
meta def precheckAfter (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ())
    (doc : System.FilePath → CurrentDocument := fun _ => elsewhere)
    (confirmUnseen := true) (force := false) : IO Precheck := do
  let dir ← scratchDir
  let expected ← FileSnapshot.take (doc dir) (filePaths (edit dir).touchedFiles)
  change dir
  precheck vscodeCaps (doc dir) (edit dir) expected confirmUnseen force

meta def createIn (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .createFile (System.Uri.pathToUri (dir / file)) "created\n"

/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval precheckAfter (createIn "new.txt")

/--
info: ImportGraph.Widget.Precheck.confirm
  "Unsaved changes to `old.txt` in the editor cannot be seen from here, and would put this edit in the wrong place."
-/
#guard_msgs in #eval precheckAfter (insertInto "old.txt")

/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval precheckAfter (insertInto "old.txt") (confirmUnseen := false)

/--
info: ImportGraph.Widget.Precheck.confirm
  "`old.txt` has changed since this link was made. Unsaved changes to `old.txt` in the editor cannot be seen from here, and would put this edit in the wrong place."
-/
#guard_msgs in #eval precheckAfter (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval precheckAfter (insertInto "old.txt") (force := true) fun dir =>
  IO.FS.writeFile (dir / "old.txt") "new\n"

-- Confirming does not let an edit overwrite a file.
/-- info: ImportGraph.Widget.Precheck.refuse "`new.txt` already exists." -/
#guard_msgs in #eval precheckAfter (createIn "new.txt") (force := true) fun dir =>
  IO.FS.writeFile (dir / "new.txt") "new\n"

-- Edits to the current document need no confirmation, unless it has changed.
/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval precheckAfter (insertInto "Doc.lean") (doc := docWith "a\n")

-- Files of the snapshot which the edit does not touch are not checked (as for `lazyEditLink`).
/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval do
  let dir ← scratchDir
  let expected ← FileSnapshot.take (docWith "a\n" dir) #[dir / "Doc.lean"]
  precheck vscodeCaps (docWith "b\n" dir) (createIn "new.txt" dir) expected true false
