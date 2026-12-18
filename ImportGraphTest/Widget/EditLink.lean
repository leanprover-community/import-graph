module

public import ImportGraph.Widget.EditLink
public import Lean.Elab.Command

open ImportGraph Widget Lean Elab Command Lsp

/-! ## Serialization -/

/--
info: {"documentChanges":
 [{"uri": "file:///a.txt", "kind": "create"},
  {"textDocument": {"version": null, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "hello\n"}]}]}
-/
#guard_msgs in
#eval (WorkspaceEdit.createFile "file:///a.txt" "hello\n").toJsonWithNullVersions

-- Existing versions are kept.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 3, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]}]}
-/
#guard_msgs in
#eval WorkspaceEdit.toJsonWithNullVersions <| .ofTextDocumentEdit
  { textDocument := { uri := "file:///a.txt", version? := some 3 },
    edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "x" }] }

/--
info: {"documentChanges":
 [{"uri": "file:///a.txt",
   "kind": "create",
   "annotationId": "ImportGraph.needsConfirmation"},
  {"textDocument": {"version": null, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "hello\n",
     "annotationId": "ImportGraph.needsConfirmation"}]}],
 "changeAnnotations":
 {"ImportGraph.needsConfirmation":
  {"needsConfirmation": true, "label": "Create a.txt"}}}
-/
#guard_msgs in
#eval ((WorkspaceEdit.createFile "file:///a.txt" "hello\n").requireConfirmation
  "Create a.txt").toJsonWithNullVersions

/-! ## `changes?` -/

/-- An edit which only has `changes?`. -/
meta def changesOnly : WorkspaceEdit where
  changes? := some <| (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///b.txt"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "y" }] : Array TextEdit)

-- Edits in `changes?` are moved into `documentChanges?`, so that they can be annotated.
/--
info: {"documentChanges":
 [{"textDocument": {"version": null, "uri": "file:///b.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "y",
     "annotationId": "ImportGraph.needsConfirmation"}]}],
 "changeAnnotations":
 {"ImportGraph.needsConfirmation":
  {"needsConfirmation": true, "label": "Insert y"}}}
-/
#guard_msgs in
#eval (changesOnly.requireConfirmation "Insert y").toJsonWithNullVersions

-- `changes?` is moved after existing `documentChanges?` when both are present.
/--
info: {"documentChanges":
 [{"uri": "file:///a.txt", "kind": "create"},
  {"textDocument": {"version": null, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]},
  {"textDocument": {"version": null, "uri": "file:///b.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "y"}]}]}
-/
#guard_msgs in
#eval ({ changesOnly with documentChanges? := (WorkspaceEdit.createFile "file:///a.txt" "x").documentChanges? }
  : WorkspaceEdit).toDocumentChanges.toJsonWithNullVersions

/-! ## Client capabilities -/

/-- The workspace-edit capabilities vscode-languageclient advertises (abridged). -/
meta def vscodeCaps : ClientCapabilities where
  workspace? := some {
    applyEdit? := true
    workspaceEdit? := some {
      documentChanges? := true
      resourceOperations? := #["create", "rename", "delete"]
      changeAnnotationSupport? := some { groupsOnLabel? := true } } }

meta def confirmedCreate : WorkspaceEdit :=
  (WorkspaceEdit.createFile "file:///a.txt" "").requireConfirmation "Create a.txt"

/-- info: none -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? vscodeCaps

/-- info: some "The editor does not support edits requested by the Lean server." -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? {}

/-- info: some "The editor does not support file operations of kind `create`." -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? { vscodeCaps with
  workspace? := vscodeCaps.workspace?.map fun w => { w with
    workspaceEdit? := w.workspaceEdit?.map ({ · with resourceOperations? := #["rename"] }) } }

/-- info: some "The editor cannot ask for confirmation before applying this edit." -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? { vscodeCaps with
  workspace? := vscodeCaps.workspace?.map fun w => { w with
    workspaceEdit? := w.workspaceEdit?.map ({ · with changeAnnotationSupport? := none }) } }

/-! ## Guessing why an edit was not applied -/

/-- The URI of this file, which exists. -/
meta def thisFile : IO DocumentUri := do
  return System.Uri.pathToUri ((← IO.currentDir) / "ImportGraphTest" / "Widget" / "EditLink.lean")

/-- A current document which none of the edits below touch, unless they say so. -/
meta def elsewhere : CurrentDocument := { path := "/nonexistent/Elsewhere.lean", text := "" }

/-- info: some "`EditLink.lean` already exists." -/
#guard_msgs in #eval do guessNotAppliedReason? elsewhere (.createFile (← thisFile) "")

-- An existing file takes precedence over confirmation.
/-- info: some "`EditLink.lean` already exists." -/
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

/-! ## Which files an edit touches -/

/-- info: #["file:///a.txt", "file:///b.txt", "file:///c.txt", "file:///d.txt"] -/
#guard_msgs in #eval
  ({ changesOnly with documentChanges? := some #[
      .create { uri := "file:///a.txt" },
      .rename { oldUri := "file:///b.txt", newUri := "file:///c.txt" },
      .delete { uri := "file:///d.txt" },
      .create { uri := "file:///b.txt" }] } : WorkspaceEdit).touchedFiles

/-- An edit which creates `a.txt` with contents, creates `b.txt` empty, inserts into `c.txt`, and
makes a trivial edit to `d.txt`. -/
meta def mixedEdit : WorkspaceEdit :=
  let insert uri text : DocumentChange :=
    .edit { textDocument := { uri, version? := none },
            edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := text }] }
  { documentChanges? := some #[
      .create { uri := "file:///a.txt" }, insert "file:///a.txt" "a",
      .create { uri := "file:///b.txt" }, insert "file:///b.txt" "",
      insert "file:///c.txt" "c", insert "file:///d.txt" ""] }

/-- info: (#["file:///a.txt", "file:///b.txt"], #["file:///a.txt", "file:///c.txt"]) -/
#guard_msgs in #eval (mixedEdit.createdFiles, mixedEdit.textEditedFiles)

-- Only the unseen files: neither created by the edit, nor the current document.
/-- info: #["/c.txt"] -/
#guard_msgs in #eval (unseenFiles elsewhere mixedEdit).map toString

/-- info: #[] -/
#guard_msgs in #eval unseenFiles { path := "/c.txt", text := "" } mixedEdit

-- Only the unversioned edits of the target get the version.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 7, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]},
  {"textDocument": {"version": null, "uri": "file:///b.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "y"}]}]}
-/
#guard_msgs in #eval
  ({ changesOnly with
      documentChanges? :=
        (WorkspaceEdit.insertText "file:///a.txt" ⟨0, 0⟩ "x").documentChanges? }
    : WorkspaceEdit).withVersion (· == "file:///a.txt") 7 |>.toJsonWithNullVersions

/-! ## Recording and checking files -/

-- Hashes are strings, since JavaScript numbers cannot represent every `UInt64`.
/--
info: {"state": {"present": "18446744073709551615"},
 "source": "disk",
 "path": "/a.txt"}
-/
#guard_msgs in #eval
  toJson ({ path := "/a.txt", source := .disk, state := .present (2 ^ 64 - 1) } : ExpectedFile)

/-- info: true -/
#guard_msgs in #eval
  let e : ExpectedFile := { path := "/a.txt", source := .editor, state := .present (2 ^ 64 - 1) }
  (fromJson? (toJson e) : Except String ExpectedFile).toOption == some e

/-- info: true -/
#guard_msgs in #eval
  let e : ExpectedFile := { path := "/a.txt", source := .disk, state := .absent }
  (fromJson? (toJson e) : Except String ExpectedFile).toOption == some e

/-- An empty scratch directory for these tests, with a file `old.txt` in it. -/
meta def scratchDir : IO System.FilePath := do
  let dir := (← IO.currentDir) / ".lake" / "edit-link-test"
  if ← dir.pathExists then IO.FS.removeDirAll dir
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "old.txt") "old\n"
  return dir

/-- Records the files which `edit dir` touches as seen from `before dir`, runs `change dir`, and
returns how each has changed as seen from `after dir`. -/
meta def changedReasons (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ())
    (before after : System.FilePath → CurrentDocument := fun _ => elsewhere) :
    IO (Array (Option String)) := do
  let dir ← scratchDir
  let expected ← ExpectedFile.current (before dir) (edit dir)
  change dir
  expected.mapM (·.changedReason? (after dir))

meta def insertInto (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .insertText (System.Uri.pathToUri (dir / file)) ⟨0, 0⟩ "inserted\n"

/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt")

-- Rewriting a file with the same contents does not count as a change.
/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "old\n"

-- Nor does changing its line endings.
/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "old\r\n"

/-- info: #[some "`old.txt` has changed on disk since this link was made."] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") fun dir =>
  IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: #[some "`old.txt` has been deleted on disk since this link was made."] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") fun dir =>
  IO.FS.removeFile (dir / "old.txt")

/-- info: #[some "`new.txt` has been created on disk since this link was made."] -/
#guard_msgs in #eval changedReasons (insertInto "new.txt") fun dir =>
  IO.FS.writeFile (dir / "new.txt") "new\n"

-- Files without `file://` URIs are not recorded.
/-- info: #[] -/
#guard_msgs in
#eval changedReasons (fun _ => .insertText "untitled:Untitled-1" ⟨0, 0⟩ "")

/-- `Doc.lean` in `dir`, as the current document with text `text`. -/
meta def docWith (text : String) (dir : System.FilePath) : CurrentDocument :=
  { path := dir / "Doc.lean", text }

-- The current document is read from the server's copy, not from disk: here, there is no file.
/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "Doc.lean")
  (before := docWith "a\n") (after := docWith "a\n")

/-- info: #[some "`Doc.lean` has changed in the editor since this link was made."] -/
#guard_msgs in #eval changedReasons (insertInto "Doc.lean")
  (before := docWith "a\n") (after := docWith "b\n")

-- Copies from different sources are compared by their contents.
/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") (after := fun dir =>
  { path := dir / "old.txt", text := "old\n" })

/--
info: #[some "`old.txt` has changed (comparing the editor's copy now with the copy on disk then) since this link was made."]
-/
#guard_msgs in #eval changedReasons (insertInto "old.txt") (after := fun dir =>
  { path := dir / "old.txt", text := "unsaved\n" })

/-- info: #[none] -/
#guard_msgs in #eval changedReasons (insertInto "old.txt") (after := fun _ => elsewhere)
  (before := fun dir => { path := dir / "old.txt", text := "old\n" })

/--
info: #[some "`old.txt` has changed (comparing the copy on disk now with the editor's copy then) since this link was made."]
-/
#guard_msgs in #eval changedReasons (insertInto "old.txt") (after := fun _ => elsewhere)
  (before := fun dir => { path := dir / "old.txt", text := "unsaved\n" })

/-! ## Deciding whether to send an edit -/

/-- Records the files which `edit dir` touches as seen from `elsewhere`, runs `change dir`, and
decides whether to send the edit. -/
meta def precheckAfter (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ())
    (doc : System.FilePath → CurrentDocument := fun _ => elsewhere)
    (confirmUnseen := true) (force := false) : IO Precheck := do
  let dir ← scratchDir
  let expected ← ExpectedFile.current (doc dir) (edit dir)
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
  "`old.txt` has changed on disk since this link was made. Unsaved changes to `old.txt` in the editor cannot be seen from here, and would put this edit in the wrong place."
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

-- Expected files which the edit does not touch are not checked (as for `lazyEditLink`).
/-- info: ImportGraph.Widget.Precheck.send -/
#guard_msgs in #eval do
  let dir ← scratchDir
  let expected : Array ExpectedFile :=
    #[{ path := dir / "Doc.lean", source := .editor, state := .ofText "a\n" }]
  precheck vscodeCaps (docWith "b\n" dir) (createIn "new.txt" dir) expected true false

/-! ## Unsaved changes -/

/-- The files among `old.txt` and `new.txt` which have not changed on disk after `change`, treating
`new.txt`, which does not exist before, as unchanged if it is empty. -/
meta def unsavedAfter (change : System.FilePath → IO Unit) : IO (Array String) := do
  let dir ← scratchDir
  let before ← #["old.txt", "new.txt"].mapM fun (f : String) => do
    return (dir / f, ← FileState.readDisk (dir / f))
  change dir
  return (← unsavedFiles before).filterMap (·.fileName)

/-- info: #["old.txt", "new.txt"] -/
#guard_msgs in #eval unsavedAfter fun _ => pure ()

/-- info: #["new.txt"] -/
#guard_msgs in #eval unsavedAfter fun dir => IO.FS.writeFile (dir / "old.txt") "changed\n"

/-- info: #["old.txt", "new.txt"] -/
#guard_msgs in #eval unsavedAfter fun dir => IO.FS.writeFile (dir / "new.txt") ""

/-- info: #["old.txt"] -/
#guard_msgs in #eval unsavedAfter fun dir => IO.FS.writeFile (dir / "new.txt") "created\n"

/-! ## Outcomes -/

/--
info: [{"unsaved": ["file:///a.txt"], "kind": "applied"},
 {"kind": "notApplied"},
 {"reason": "r", "kind": "notApplied"},
 {"reason": "r", "kind": "unconfirmed"},
 {"kind": "cancelled"}]
-/
#guard_msgs in #eval toJson [ApplyEditOutcome.applied #["file:///a.txt"], .notApplied none,
  .notApplied "r", .unconfirmed "r", .cancelled]

/-- info: true -/
#guard_msgs in #eval
  let outcomes := [ApplyEditOutcome.applied #["file:///a.txt"], .notApplied none,
    .notApplied "r", .unconfirmed "r", .cancelled]
  outcomes.all fun o => (fromJson? (toJson o) : Except String _).toOption == some o

/-! ## Cancelling -/

-- Calls are cancelled by number, whichever of applying and cancelling sees the number first.
/-- info: [(false, true), (true, true), (false, false)] -/
#guard_msgs in #eval show IO _ from do
  let c ← EditCancellation.new
  -- Call 1 starts, then is cancelled.
  let tk1 ← c.token 1
  let before := ← tk1.isSet
  (← c.token 1).set
  -- Call 2 is cancelled before it starts.
  (← c.token 2).set
  let tk2 ← c.token 2
  -- Call 3 starts; a late cancellation of call 2 does not affect it.
  let tk3 ← c.token 3
  (← c.token 2).set
  return [(before, ← tk1.isSet), (← tk2.isSet, ← tk2.isSet), (← tk3.isSet, ← tk3.isSet)]

/-! ## Lazy edits -/

/-- Runs `lazy.compute`, and shows the text the edit inserts or the error. -/
meta def showComputed (lazy : LazyEdit) : IO String := do
  return match ← lazy.compute (← IO.CancelToken.new) with
    | .ok edit =>
      let texts := (edit.documentChanges?.getD #[]).flatMap fun
        | .edit e => e.edits.map (·.newText)
        | _ => #[]
      s!"ok: {texts}"
    | .error msg => s!"error: {msg}"

-- The edit is computed only when `compute` is run, each time it is run.
/-- info: (0, 2, 2) -/
#guard_msgs in #eval show CoreM _ from do
  let count ← IO.mkRef 0
  let lazy ← LazyEdit.ofCoreM do
    count.modify (· + 1)
    return .insertText "file:///count.txt" ⟨0, 0⟩ ""
  let before ← count.get
  discard <| lazy.compute (← IO.CancelToken.new)
  discard <| lazy.compute (← IO.CancelToken.new)
  return (before, ← count.get, 2)

-- The edit is computed in the context in which `ofCoreM` was run.
/-- info: "ok: #[7]" -/
#guard_msgs in #eval show CoreM _ from do
  let lazy ← withOptions (maxRecDepth.set · 7) <| LazyEdit.ofCoreM do
    return .insertText "file:///opt.txt" ⟨0, 0⟩ (toString (maxRecDepth.get (← getOptions)))
  showComputed lazy

-- Setting the cancel token interrupts the computation wherever it checks for interruption.
/-- info: (false, true) -/
#guard_msgs in #eval show CoreM _ from do
  let finished ← IO.mkRef false
  let lazy ← LazyEdit.ofCoreM do
    for _ in [0:1000] do
      Core.checkSystem "test"
    finished.set true
    return .insertText "file:///a.txt" ⟨0, 0⟩ ""
  let cancelTk ← IO.CancelToken.new
  cancelTk.set
  let result ← lazy.compute cancelTk
  return (← finished.get, result matches .error _)

/-- info: "error: boom" -/
#guard_msgs in #eval show CoreM _ from do
  showComputed (← LazyEdit.ofCoreM (throwError "boom"))

/-! ## Manual checks

Click the links in the infoview, in order. They edit files in `.lake/edit-link-demo/`; to start
over, delete that directory and restart this file. Expected outcomes:

1. Creates `new.txt`. The icon turns into a check mark, and the link stays clickable: clicking it
   again asks "This edit has already been applied." with `[apply anyway]` and `[cancel]`.
   `[cancel]` returns to the check mark; `[apply anyway]` shows "`new.txt` already exists."
2. Does not overwrite `new.txt`: shows the warning "`new.txt` already exists."
   (The editor is not asked.)
3. Asks to confirm inserting into `existing.txt` (which `#edit_link_demo` creates), since unsaved
   changes to it cannot be seen. `[apply anyway]` inserts a line at the top. **Experiment:** if
   VS Code leaves the change unsaved, the widget says "Not yet saved: `existing.txt`", and clicking
   the name opens it. Record which happens.
4. Asks to confirm inserting into `new.txt`, which did not exist when the link was made: "`new.txt`
   has been created on disk since this link was made." (if link 1 was clicked), and the unsaved
   changes concern.
5. Inserts a line at the top of `new.txt` without asking (`checkUpToDate := false`,
   `confirmUnseen := false`).
6. The same, but VS Code asks for confirmation (`requireConfirmation`). Cancel the first time: this
   should show "The edit was cancelled." Then click again and accept.
7. Creates `revealed.txt` and opens it.
8. A `new-file` codicon alone, with the hover text "Create icon.txt": creates `icon.txt`. While
   pending and once applied, the codicon is replaced by a spinner and then a check.
9. Text without a codicon: creates `plain.txt`. A check appears before the text once applied.
10. Appends a comment to the end of this file, without asking: it is the current document. Undo
    it. Then type something below `#edit_link_demo` without saving, and click again: it asks to
    confirm, since "`EditLink.lean` has changed in the editor since this link was made."
11. Lazy: counts the lines of `existing.txt` on disk when clicked, and inserts the count at its top
    (after confirming, as in 3). Clicking `[apply anyway]` again after saving shows a new count.
12. Lazy, failing: shows "Could not compute the edit: " followed by the error.
13. Lazy and slow (about five seconds): shows a spinner and `[cancel]`. `[cancel]` shows
    "Cancelling..." with `[stop waiting]`, then returns to the initial state, and `slow.txt` is not
    created. Letting it finish creates `slow.txt`.
14. Lazy, slow and uninterruptible (about five seconds; it never checks for interruption): after
    `[cancel]`, it stays "Cancelling..." until the computation ends, then returns to the initial
    state without creating `stuck.txt`. `[stop waiting]` returns to the initial state at once.
-/

elab "#edit_link_demo" : command => liftCoreM do
  let dir := (← IO.currentDir) / ".lake" / "edit-link-demo"
  unless ← (dir / "existing.txt").pathExists do
    IO.FS.createDirAll dir
    IO.FS.writeFile (dir / "existing.txt") "existing\n"
  let newTxt := System.Uri.pathToUri (dir / "new.txt")
  let existingTxt := System.Uri.pathToUri (dir / "existing.txt")
  let revealedTxt := System.Uri.pathToUri (dir / "revealed.txt")
  let insert uri := WorkspaceEdit.insertText uri ⟨0, 0⟩ "inserted at the top\n"
  let fileMap ← getFileMap
  let thisFile := System.Uri.pathToUri (← getFileName)
  let endOfThisFile := fileMap.utf8PosToLspPos fileMap.source.rawEndPos
  let msgs := [
    ← editLink (.createFile newTxt "created\n") "1. Create new.txt",
    ← editLink (.createFile newTxt "overwritten!\n") "2. Create new.txt again",
    ← editLink (insert existingTxt) "3. Insert into existing.txt",
    ← editLink (insert newTxt) "4. Insert into new.txt",
    ← editLink (insert newTxt) "5. Insert into new.txt (unchecked)" (checkUpToDate := false)
      (confirmUnseen := false),
    ← editLink ((insert newTxt).requireConfirmation "Insert into new.txt")
      "6. Insert into new.txt (unchecked, VS Code confirms)" (checkUpToDate := false)
      (confirmUnseen := false),
    ← editLink (.createFile revealedTxt "revealed\n") "7. Create and open revealed.txt"
      (reveal? := some { uri := revealedTxt, range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩ }),
    ← editLink (.createFile (System.Uri.pathToUri (dir / "icon.txt")) "icon\n") .iconOnly
      (icon := "new-file") (hoverText := "Create icon.txt"),
    ← editLink (.createFile (System.Uri.pathToUri (dir / "plain.txt")) "plain\n")
      (.text "9. Create plain.txt" (hasIcon := false)),
    ← editLink (.insertText thisFile endOfThisFile "\n-- appended by link 10\n")
      "10. Append a comment to this file",
    ← lazyEditLink (display := "11. Insert the line count of existing.txt (lazy)") do
      let lines := (← IO.FS.lines (dir / "existing.txt")).size
      return .insertText existingTxt ⟨0, 0⟩ s!"{lines} lines when clicked\n",
    ← lazyEditLink (display := "12. Fail to compute an edit (lazy)") do
      throwError "this edit cannot be computed",
    ← lazyEditLink (display := "13. Create slow.txt slowly (lazy)") do
      for _ in [0:50] do
        IO.sleep 100
        Core.checkSystem "edit link demo"
      return .createFile (System.Uri.pathToUri (dir / "slow.txt")) "slow\n",
    ← lazyEditLink (display := "14. Create stuck.txt slowly, uninterruptibly (lazy)") do
      IO.sleep 5000
      return .createFile (System.Uri.pathToUri (dir / "stuck.txt")) "stuck\n",
  ]
  logInfo m!"{m!"\n".joinSep msgs}"

#edit_link_demo
