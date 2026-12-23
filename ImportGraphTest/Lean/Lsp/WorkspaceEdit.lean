module

public meta import ImportGraph.Lean.Lsp.WorkspaceEdit
public import Lean.Elab.Command

open Lean Lsp ImportGraph ImportGraph.Lean.Lsp

/-! ## Serialization -/

-- TODO: remove all uses of `_toJsonWithNullVersions` in this file when lean4#17154 lands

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
#eval (WorkspaceEdit.createFile "file:///a.txt" "hello\n")._toJsonWithNullVersions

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
#eval WorkspaceEdit._toJsonWithNullVersions <| .ofTextDocumentEdit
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
  "Create a.txt")._toJsonWithNullVersions

/-! ## `changes?` -/

/-- An edit which only has `changes?`. -/
public meta def changesOnly : WorkspaceEdit where
  changes? := some <| (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///b.txt"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "y" }] : Array TextEdit)

-- Edits in `changes?` are copied into `documentChanges?`, so that they can be annotated.
/--
info: {"documentChanges":
 [{"textDocument": {"version": null, "uri": "file:///b.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "y",
     "annotationId": "ImportGraph.needsConfirmation"}]}],
 "changes":
 {"file:///b.txt":
  [{"range":
    {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
    "newText": "y"}]},
 "changeAnnotations":
 {"ImportGraph.needsConfirmation":
  {"needsConfirmation": true, "label": "Insert y"}}}
-/
#guard_msgs in
#eval (changesOnly.requireConfirmation "Insert y")._toJsonWithNullVersions

-- An edit which has both `documentChanges?` and `changes?`.
public meta def bothFields : WorkspaceEdit := { changesOnly with
  documentChanges? := (WorkspaceEdit.insertTextAt "file:///a.txt" ⟨0, 0⟩ "x").documentChanges? }

-- Only `documentChanges?` is annotated when both are present, and `changes?` is kept.
/--
info: {"documentChanges":
 [{"textDocument": {"version": null, "uri": "file:///a.txt"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x",
     "annotationId": "ImportGraph.needsConfirmation"}]}],
 "changes":
 {"file:///b.txt":
  [{"range":
    {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
    "newText": "y"}]},
 "changeAnnotations":
 {"ImportGraph.needsConfirmation":
  {"needsConfirmation": true, "label": "Insert x"}}}
-/
#guard_msgs in
#eval (bothFields.requireConfirmation "Insert x")._toJsonWithNullVersions

-- `changes?` counts only without `documentChanges?`.
/-- info: (Std.TreeSet.ofList ["file:///b.txt"], Std.TreeSet.ofList ["file:///a.txt"]) -/
#guard_msgs in #eval (changesOnly.touchedFiles, bothFields.touchedFiles)

/-! ## Client capabilities -/

/-- The workspace-edit capabilities vscode-languageclient advertises (abridged). -/
public meta def vscodeCaps : ClientCapabilities where
  workspace? := some {
    applyEdit? := true
    workspaceEdit? := some {
      documentChanges? := true
      resourceOperations? := #["create", "rename", "delete"]
      changeAnnotationSupport? := some { groupsOnLabel? := true } } }

public meta def confirmedCreate : WorkspaceEdit :=
  (WorkspaceEdit.createFile "file:///a.txt" "").requireConfirmation "Create a.txt"

/-- info: none -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? vscodeCaps

/-- info: some "The editor does not support edits requested by the Lean server." -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? {}

/-- info: some "The editor does not support file operations of kind `create`." -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? { vscodeCaps with
  workspace? := vscodeCaps.workspace?.map fun w => { w with
    workspaceEdit? := w.workspaceEdit?.map ({ · with resourceOperations? := #["rename"] }) } }

/-- The capabilities of `vscodeCaps`, without support for change annotations. -/
public meta def noAnnotationCaps : ClientCapabilities := { vscodeCaps with
  workspace? := vscodeCaps.workspace?.map fun w => { w with
    workspaceEdit? := w.workspaceEdit?.map ({ · with changeAnnotationSupport? := none }) } }

-- Without support for change annotations, the editor can still apply the edit, but not ask first.
/-- info: none -/
#guard_msgs in #eval confirmedCreate.unsupportedReason? noAnnotationCaps

/-- info: some "The editor cannot ask for confirmation before applying this edit." -/
#guard_msgs in #eval confirmedCreate.confirmationUnsupportedReason? noAnnotationCaps

/-- info: none -/
#guard_msgs in #eval confirmedCreate.confirmationUnsupportedReason? vscodeCaps

-- An edit which needs no confirmation needs no support for it.
/-- info: none -/
#guard_msgs in #eval
  (WorkspaceEdit.createFile "file:///a.txt" "").confirmationUnsupportedReason? noAnnotationCaps

-- An edit only in `changes?` is still checked for confirmation.
/-- info: some "The editor cannot ask for confirmation before applying this edit." -/
#guard_msgs in #eval
  ({ changesOnly with changeAnnotations? := confirmedCreate.changeAnnotations? } : WorkspaceEdit)
    |>.confirmationUnsupportedReason? noAnnotationCaps

/-- An edit in `changes?` which needs confirmation, as `requireConfirmation` would mark it in
`documentChanges?`. -/
public meta def confirmedChange : WorkspaceEdit where
  changes? := some <| (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///b.txt"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "y"
         annotationId? := WorkspaceEdit.confirmationAnnotationId }] : Array TextEdit)
  changeAnnotations? := confirmedCreate.changeAnnotations?

-- Its annotation may be dropped.
/-- info: some "The editor may not ask for confirmation of the edits in `changes`." -/
#guard_msgs in #eval confirmedChange.confirmationUnsupportedReason? vscodeCaps

-- An annotation which does not ask for confirmation does not matter.
/-- info: none -/
#guard_msgs in #eval
  let annotations := (∅ : Std.TreeMap String ChangeAnnotation)
    |>.insert WorkspaceEdit.confirmationAnnotationId { label := "Insert y" }
    |>.insert "other" { label := "Other", needsConfirmation := true }
  let edit : WorkspaceEdit := { confirmedChange with changeAnnotations? := annotations }
  edit.confirmationUnsupportedReason? vscodeCaps

-- `changes?` does not matter if there are `documentChanges?`.
/-- info: none -/
#guard_msgs in #eval
  { confirmedChange with documentChanges? := confirmedCreate.documentChanges? }
    |> (WorkspaceEdit.confirmationUnsupportedReason? vscodeCaps)

-- Copied into `documentChanges?`, it is kept.
/-- info: none -/
#guard_msgs in #eval
  confirmedChange.copyChangesToDocumentChanges.confirmationUnsupportedReason? vscodeCaps

/-- The capabilities of `vscodeCaps`, without support for `documentChanges`. -/
public meta def noDocumentChangesCaps : ClientCapabilities := { vscodeCaps with
  workspace? := vscodeCaps.workspace?.map fun w => { w with
    workspaceEdit? := w.workspaceEdit?.map ({ · with documentChanges? := none }) } }

-- The editor can use `changes?` instead, but not ask first.
/-- info: none -/
#guard_msgs in #eval
  (changesOnly.requireConfirmation "Insert y").unsupportedReason? noDocumentChangesCaps

/-- info: some "The editor cannot ask for confirmation before applying this edit." -/
#guard_msgs in #eval
  (changesOnly.requireConfirmation "Insert y").confirmationUnsupportedReason? noDocumentChangesCaps

/-- info: some "The editor does not support this kind of edit (`documentChanges`)." -/
#guard_msgs in #eval
  (WorkspaceEdit.insertTextAt "file:///a.txt" ⟨0, 0⟩ "x").unsupportedReason? noDocumentChangesCaps

/-! ## Which files an edit touches -/

/-- info: Std.TreeSet.ofList ["file:///a.txt", "file:///b.txt", "file:///c.txt", "file:///d.txt"] -/
#guard_msgs in #eval
  ({ documentChanges? := some #[
      .create { uri := "file:///a.txt" },
      .rename { oldUri := "file:///b.txt", newUri := "file:///c.txt" },
      .delete { uri := "file:///d.txt" },
      .create { uri := "file:///b.txt" }] } : WorkspaceEdit).touchedFiles

/-- An edit which creates `a.txt` with contents, creates `b.txt` empty, inserts into `c.txt`, and
makes a trivial edit to `d.txt`. -/
public meta def mixedEdit : WorkspaceEdit :=
  let insert uri text : DocumentChange :=
    .edit { textDocument := { uri, version? := none },
            edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := text }] }
  { documentChanges? := some #[
      .create { uri := "file:///a.txt" }, insert "file:///a.txt" "a",
      .create { uri := "file:///b.txt" }, insert "file:///b.txt" "",
      insert "file:///c.txt" "c", insert "file:///d.txt" ""] }

/--
info: (Std.TreeSet.ofList ["file:///a.txt", "file:///b.txt"], Std.TreeSet.ofList ["file:///a.txt", "file:///c.txt"])
-/
#guard_msgs in #eval (mixedEdit.createdFiles, mixedEdit.textEditedFiles)

/-- info: Std.TreeSet.ofList ["file:///a.txt", "file:///b.txt", "file:///c.txt", "file:///d.txt"] -/
#guard_msgs in #eval
  ({ documentChanges? := some #[
      .create { uri := "file:///a.txt" },
      .rename { oldUri := "file:///b.txt", newUri := "file:///c.txt" },
      .delete { uri := "file:///d.txt" }] } : WorkspaceEdit).resourceOperationFiles

/--
info: (Std.TreeSet.ofList ["file:///d.txt"], Std.TreeSet.ofList ["file:///c.txt"])
-/
#guard_msgs in #eval
  let edit : WorkspaceEdit := { documentChanges? := some #[
      .create { uri := "file:///a.txt" },
      .rename { oldUri := "file:///b.txt", newUri := "file:///c.txt" },
      .delete { uri := "file:///d.txt" }] }
  (edit.deletedFiles, edit.renameTargets)

-- The topmost change to the first file changed: deleting a file does not change it, and trivial
-- edits are not changes.
/--
info: {"uri": "file:///a.txt",
 "range":
 {"start": {"line": 3, "character": 0}, "end": {"line": 3, "character": 0}}}
-/
#guard_msgs in #eval
  let edit (line : Nat) (text := "x") : TextEdit :=
    { range := ⟨⟨line, 0⟩, ⟨line, 0⟩⟩, newText := text }
  toJson ({ documentChanges? := some #[
      .delete { uri := "file:///d.txt" },
      .edit { textDocument := { uri := "file:///a.txt" }, edits := #[edit 5, edit 0 "", edit 3] },
      .create { uri := "file:///b.txt" }] } : WorkspaceEdit).firstEditLocation?

/--
info: {"uri": "file:///b.txt",
 "range":
 {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}}}
-/
#guard_msgs in #eval
  let edit : WorkspaceEdit := { documentChanges? := some #[.create { uri := "file:///b.txt" }] }
  toJson edit.firstEditLocation?

/-- info: null -/
#guard_msgs in #eval
  let edit : WorkspaceEdit := { documentChanges? := some #[.delete { uri := "file:///d.txt" }] }
  toJson edit.firstEditLocation?

-- The topmost over all the edits to the file, including in later `TextDocumentEdit`s.
/--
info: {"uri": "file:///a.txt",
 "range":
 {"start": {"line": 2, "character": 0}, "end": {"line": 2, "character": 0}}}
-/
#guard_msgs in #eval
  let insertAt (line : Nat) : TextEdit :=
    { range := ⟨⟨line, 0⟩, ⟨line, 0⟩⟩, newText := "x" }
  let edit : WorkspaceEdit := { documentChanges? := some #[
    .edit { textDocument := { uri := "file:///a.txt" }, edits := #[insertAt 4] },
    .edit { textDocument := { uri := "file:///b.txt" }, edits := #[insertAt 0] },
    .edit { textDocument := { uri := "file:///a.txt" }, edits := #[insertAt 2] }] }
  toJson edit.firstEditLocation?

/-- A change which inserts `x` at the start of line `line` of `uri`. -/
meta def insertLine (uri : DocumentUri) (line : Nat) : DocumentChange :=
  .edit {
    textDocument := { uri }
    edits := #[{ range := ⟨⟨line, 0⟩, ⟨line, 0⟩⟩, newText := "x" }] }

/-- The document and line of `firstEditLocation?` for the edit made of `changes`. -/
meta def firstEditLine? (changes : Array DocumentChange) : Option (DocumentUri × Nat) :=
  ({ documentChanges? := some changes } : WorkspaceEdit).firstEditLocation?.map fun loc =>
    (loc.uri, loc.range.start.line)

-- A renamed document is found under its new name, also when it is edited under that name.
/-- info: some ("file:///b.txt", 5) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5,
  .rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" }]

/-- info: some ("file:///b.txt", 2) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5,
  .rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" }, insertLine "file:///b.txt" 2]

-- A document which is only renamed is located at its start.
/-- info: some ("file:///b.txt", 0) -/
#guard_msgs in #eval firstEditLine? #[
  .rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" }, insertLine "file:///c.txt" 3]

-- A document deleted afterwards is skipped.
/-- info: some ("file:///c.txt", 1) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5,
  .delete { uri := "file:///a.txt" }, insertLine "file:///c.txt" 1]

-- Changes to other documents before the deletion count, as do later changes to the deleted one.
/-- info: some ("file:///c.txt", 1) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5, insertLine "file:///c.txt" 1,
  .delete { uri := "file:///a.txt" }, insertLine "file:///d.txt" 2]

/-- info: some ("file:///a.txt", 2) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5, insertLine "file:///a.txt" 7,
  .delete { uri := "file:///a.txt" }, insertLine "file:///a.txt" 2]

-- A document overwritten afterwards is a new document, changed from its start, in its place.
/-- info: some ("file:///a.txt", 0) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5,
  .create { uri := "file:///a.txt", options? := some { overwrite := true } },
  insertLine "file:///c.txt" 1]

/-- info: some ("file:///a.txt", 0) -/
#guard_msgs in #eval firstEditLine? #[insertLine "file:///a.txt" 5,
  .rename { oldUri := "file:///b.txt", newUri := "file:///a.txt" }]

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
  (WorkspaceEdit.insertTextAt "file:///a.txt" ⟨0, 0⟩ "x" ++
      .insertTextAt "file:///b.txt" ⟨0, 0⟩ "y")
    |>.fillMissingVersions (fun uri => if uri == "file:///a.txt" then some 7 else none)
    |>._toJsonWithNullVersions

-- Edits in `changes?` are left as they are.
/--
info: {"changes":
 {"file:///b.txt":
  [{"range":
    {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
    "newText": "y"}]}}
-/
#guard_msgs in #eval (changesOnly.fillMissingVersions fun _ => some 7)._toJsonWithNullVersions

/-! ## Codicons -/

/-- The codicon for each of these edits, in order. -/
meta def codicons (edits : List WorkspaceEdit) : List (Option String) :=
  edits.map (·.codicon?)

/--
info: [some "new-file", some "trash", some "diff-renamed", some "diff-single", some "diff-multiple", some "diff-multiple",
  none, none]
-/
#guard_msgs in #eval codicons [
  -- Creating a file with its text.
  .createFile "file:///a.txt" "hello\n",
  { documentChanges? := some #[.delete { uri := "file:///a.txt" }] },
  { documentChanges? := some #[.rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" }] },
  .insertTextAt "file:///a.txt" ⟨0, 0⟩ "x",
  .insertTextAt "file:///a.txt" ⟨0, 0⟩ "x" ++ .insertTextAt "file:///b.txt" ⟨0, 0⟩ "y",
  -- Creating one file and editing another.
  .createFile "file:///a.txt" "hello\n" ++ .insertTextAt "file:///b.txt" ⟨0, 0⟩ "y",
  -- Nothing, and a trivial text edit.
  ∅,
  .insertTextAt "file:///a.txt" ⟨0, 0⟩ ""]

-- Renaming a file and editing its text under its new name changes one file.
/-- info: some "diff-single" -/
#guard_msgs in #eval ({ documentChanges? := some #[
  .rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" },
  .edit { textDocument := { uri := "file:///b.txt" }, edits := #[
    { range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "x" }] }] } : WorkspaceEdit).codicon?
