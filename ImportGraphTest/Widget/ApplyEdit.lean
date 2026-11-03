module

public import ImportGraph.Widget.ApplyEdit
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
  return System.Uri.pathToUri ((← IO.currentDir) / "ImportGraphTest" / "Widget" / "ApplyEdit.lean")

/-- info: some "ApplyEdit.lean already exists; nothing was changed." -/
#guard_msgs in #eval do guessNotAppliedReason? (.createFile (← thisFile) "")

-- An existing file takes precedence over confirmation.
/-- info: some "ApplyEdit.lean already exists; nothing was changed." -/
#guard_msgs in #eval do guessNotAppliedReason? ((WorkspaceEdit.createFile (← thisFile) "").requireConfirmation "")

/-- info: some "The edit was cancelled." -/
#guard_msgs in #eval guessNotAppliedReason? confirmedCreate

/-- info: none -/
#guard_msgs in #eval guessNotAppliedReason? (.createFile "file:///nonexistent/a.txt" "")

/-! ## Manual checks

Click the links in the infoview, in order. They edit files in `.lake/apply-edit-demo/`; delete that
directory to start over. Expected outcomes:

1. Creates `new.txt`. The link turns into a check mark.
2. Does not overwrite `new.txt`: shows the warning "new.txt already exists; nothing was changed."
   (The editor is not asked.)
3. Inserts a line at the top of `new.txt`, in the background if it is not open.
4. The same, but the editor should ask for confirmation first. Cancel the first time: this should
   show "The edit was cancelled." and the link should stay clickable. Then click again and accept.
5. Creates `revealed.txt` and opens it.
-/

elab "#apply_edit_demo" : command => liftCoreM do
  let dir := (← IO.currentDir) / ".lake" / "apply-edit-demo"
  let newTxt := System.Uri.pathToUri (dir / "new.txt")
  let revealedTxt := System.Uri.pathToUri (dir / "revealed.txt")
  let insert := WorkspaceEdit.insertText newTxt ⟨0, 0⟩ "inserted at the top\n"
  let msgs := [
    ← applyEditLink (.createFile newTxt "created\n") "1. Create new.txt",
    ← applyEditLink (.createFile newTxt "overwritten!\n") "2. Create new.txt again",
    ← applyEditLink insert "3. Insert into new.txt",
    ← applyEditLink (insert.requireConfirmation "Insert into new.txt") "4. Insert into new.txt (confirm)",
    ← applyEditLink (.createFile revealedTxt "revealed\n") "5. Create and open revealed.txt"
      (reveal? := some { uri := revealedTxt, range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩ }),
  ]
  logInfo m!"{m!"\n".joinSep msgs}"


#apply_edit_demo
