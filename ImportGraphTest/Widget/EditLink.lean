module

public import ImportGraph.Widget.EditLink
public meta import ImportGraphTest.Lean.Lsp.WorkspaceEdit
public import Lean.Elab.Command

open ImportGraph Widget Lean Server Elab Command Lsp

/-! ## Outcomes -/

/--
info: [{"applied": {"toShow": [{"uri": "file:///a.txt"}]}},
 {"notApplied": {"reason": "r"}},
 {"failed": {"reason": "r"}},
 {"unsupported": {"reason": "r"}},
 {"filesAlreadyExist": {"reason": "r"}},
 {"unconfirmed": {"reason": "r"}},
 "cancelled"]
-/
#guard_msgs in #eval toJson [ApplyEditOutcome.applied #[{ uri := "file:///a.txt" }],
  .notApplied "r", .failed "r", .unsupported "r", .filesAlreadyExist "r", .unconfirmed "r",
  .cancelled]

/-- info: true -/
#guard_msgs in #eval
  let outcomes := [ApplyEditOutcome.applied #[{ uri := "file:///a.txt" }], .notApplied "r",
    .failed "r", .unsupported "r", .filesAlreadyExist "r", .unconfirmed "r", .cancelled]
  outcomes.all fun o => (fromJson? (toJson o) : Except String _).toOption == some o

/-! ## When the editor does not apply an edit -/

-- The outcome when the editor did not apply `edit`, sent from the document at `uri`.
meta def outcomeOf (edit : WorkspaceEdit) (failureReason? : Option String := none)
    (uri : DocumentUri := "file:///nonexistent/Doc.lean") : IO ApplyEditOutcome :=
  notAppliedOutcome { (default : DocumentMeta) with uri } edit failureReason?

-- An edit to the text of the current document was out of date.
meta def insertInDoc : WorkspaceEdit := .insertTextAt "file:///nonexistent/Doc.lean" ⟨0, 0⟩ "x"

/--
info: ImportGraph.Widget.ApplyEditOutcome.notApplied "`Doc.lean` changed in the editor while the edit was being applied."
-/
#guard_msgs in #eval outcomeOf insertInDoc

-- The editor's own reason is preferred.
/-- info: ImportGraph.Widget.ApplyEditOutcome.notApplied "reason" -/
#guard_msgs in #eval outcomeOf insertInDoc (failureReason? := "reason")

-- A document without a `file://` URI is recognized by its URI.
/--
info: ImportGraph.Widget.ApplyEditOutcome.notApplied
  "`untitled:Untitled-1` changed in the editor while the edit was being applied."
-/
#guard_msgs in #eval
  outcomeOf (.insertTextAt "untitled:Untitled-1" ⟨0, 0⟩ "x") (uri := "untitled:Untitled-1")

-- Edits in `changes?` carry no version, so the document having changed does not explain it.
/--
info: ImportGraph.Widget.ApplyEditOutcome.notApplied "The editor did not apply the edit, and did not say why."
-/
#guard_msgs in #eval
  let changes := (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///nonexistent/Doc.lean"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "x" }] : Array TextEdit)
  outcomeOf { changes? := changes }

-- Nothing explains it.
/--
info: ImportGraph.Widget.ApplyEditOutcome.notApplied "The editor did not apply the edit, and did not say why."
-/
#guard_msgs in #eval outcomeOf (.createFile "file:///nonexistent/a.txt" "")

-- The user probably declined.
/-- info: ImportGraph.Widget.ApplyEditOutcome.notApplied "The edit was not applied." -/
#guard_msgs in #eval outcomeOf <|
  (WorkspaceEdit.createFile "file:///nonexistent/a.txt" "").requireConfirmation "Create a.txt"

-- A file in the way comes before any other reason.
/--
info: ImportGraph.Widget.ApplyEditOutcome.filesAlreadyExist "`EditLink.lean` already exists."
-/
#guard_msgs in run_cmd do
  let path ← IO.FS.realPath (← getFileName)
  let edit := .createFile (System.Uri.pathToUri path) ""
  logInfo (repr (← outcomeOf edit (failureReason? := "reason")))

/-! ## Displays, as the widget reads them -/

/--
info: [{"hoverText": "Apply edit",
  "content": {"text": {"text": "a", "hasIcon": true}}},
 {"hoverText": "Apply edit", "content": "iconOnly"},
 {"hoverText": "Apply edit",
  "content": {"text": {"text": "b", "hasIcon": true}},
  "confirmInEditorDisplay":
  {"side": "before",
   "icon": "surround-with",
   "hoverText": "Review and apply in editor preview",
   "content": "iconOnly"}},
 {"iconOverride": "beaker",
  "hoverText": "hover",
  "content": {"text": {"text": "c", "hasIcon": false}},
  "confirmInEditorDisplay":
  {"side": "after",
   "icon": "surround-with",
   "hoverText": "Review and apply in editor preview",
   "editorLabel": "label",
   "content": {"text": {"text": "review", "hasIcon": true}}}}]
-/
#guard_msgs in #eval toJson [("a" : EditLinkDisplay), .iconOnly, .confirming "b",
  { content := .text "c" (hasIcon := false), iconOverride? := "beaker", hoverText := "hover",
    confirmInEditorDisplay? :=
      some { side := .after, content := "review", editorLabel? := "label" } }]

/-- An edit inserting at the start of a file, which needs no confirmation. -/
meta def insertAtStart : WorkspaceEdit := .insertTextAt "file:///nonexistent/a.txt" ⟨0, 0⟩ "x"

/-- info: [review] [apply] b -/
#guard_msgs in run_cmd liftCoreM do logInfo (← editLink insertAtStart (.confirming "b"))

-- There is no second link to ask for confirmation in the editor if the edit itself does.
/-- info: [apply] b -/
#guard_msgs in run_cmd liftCoreM do
  logInfo (← editLink (insertAtStart.requireConfirmation "label") (.confirming "b"))

/-! ## What is shown once an edit is applied -/

/-- A current document. -/
meta def currentFile : DocumentMeta := { (default : DocumentMeta) with uri := "file:///d/Doc.lean" }

/-- An edit inserting at the start of line 2 of `a.txt`. -/
meta def insertA : WorkspaceEdit := .insertTextAt "file:///d/a.txt" ⟨2, 0⟩ "x"

-- The unsaved files, then the start of the first change.
/--
info: [{"uri": "file:///d/b.txt"},
 {"uri": "file:///d/a.txt",
  "selection":
  {"start": {"line": 2, "character": 0}, "end": {"line": 2, "character": 0}}}]
-/
#guard_msgs in #eval toJson <| documentsToShow currentFile insertA #["file:///d/b.txt"] .firstEdit

/-- info: [] -/
#guard_msgs in #eval toJson <| documentsToShow currentFile insertA #[] .none

-- The current document again, after the unsaved files.
/-- info: [{"uri": "file:///d/b.txt"}, {"uri": "file:///d/Doc.lean"}] -/
#guard_msgs in #eval toJson <| documentsToShow currentFile insertA #["file:///d/b.txt"] .none

/--
info: [{"uri": "file:///d/c.txt",
  "selection":
  {"start": {"line": 1, "character": 0}, "end": {"line": 1, "character": 3}}}]
-/
#guard_msgs in #eval toJson <|
  documentsToShow currentFile insertA #[]
    (.location { uri := "file:///d/c.txt", range := ⟨⟨1, 0⟩, ⟨1, 3⟩⟩ })

-- An edit without a location to show, as with `.none`.
/-- info: [{"uri": "file:///d/b.txt"}, {"uri": "file:///d/Doc.lean"}] -/
#guard_msgs in #eval toJson <|
  documentsToShow currentFile { documentChanges? := some #[.delete { uri := "file:///d/a.txt" }] }
    #["file:///d/b.txt"] .firstEdit

/-! ## Code actions -/

meta def linkFrom (source : EditSource) (prior? : Option PriorApplication := none)
    (progress : EditProgress := .idle) : IO EditLinkData := do
  let baseline? ← match source with
    | .eager edit | .lazy _ (some edit) =>
      some <$> Baseline.record currentFile.uri currentFile.text edit
    | .lazy _ none => pure none
  let priorApplication ← IO.mkRef prior?
  let progress ← IO.mkRef progress
  let cancellation ← CallCancellation.new
  return { source, reveal := .none, baseline?,
           confirmCfg := {}, cancellation, priorApplication, progress }

/-- A link to `edit` from `currentFile`, whose edit was applied before as `prior?` says, and with
which `progress` is under way. -/
meta def linkTo (edit : WorkspaceEdit) (prior? : Option PriorApplication := none)
    (progress : EditProgress := .idle) : IO EditLinkData :=
  linkFrom (.eager edit) prior? progress

/-- Logs the edit which the code action of `link` gives, or why it gives none. -/
meta def logCodeActionEdit (link : EditLinkData) (caps := vscodeCaps) : CommandElabM Unit := do
  match ← link.codeActionEdit caps currentFile "Title" with
  -- TODO: remove `_toJsonWithNullVersions` when lean4#17154 lands
  | .ok edit => logInfo (toString edit._toJsonWithNullVersions)
  | .error reason => logInfo reason

-- An edit to the current document is given its version.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 0, "uri": "file:///d/Doc.lean"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]}]}
-/
#guard_msgs in run_cmd do logCodeActionEdit (← linkTo (.insertTextAt currentFile.uri ⟨0, 0⟩ "x"))

-- Unlike clicking the link, a code action does not need the editor to support
-- `workspace/applyEdit`.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 0, "uri": "file:///d/Doc.lean"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]}]}
-/
#guard_msgs in run_cmd do
  logCodeActionEdit (← linkTo (.insertTextAt currentFile.uri ⟨0, 0⟩ "x"))
    (caps := { vscodeCaps with
      workspace? := vscodeCaps.workspace?.map ({ · with applyEdit? := none }) })

-- An edit which needs confirmation asks for it in the editor, with the reason.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 0, "uri": "file:///d/Doc.lean"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x",
     "annotationId": "ImportGraph.needsConfirmation"}]}],
 "changeAnnotations":
 {"ImportGraph.needsConfirmation":
  {"needsConfirmation": true,
   "label": "Title",
   "description": "This edit has already been applied."}}}
-/
#guard_msgs in run_cmd do
  logCodeActionEdit
    (← linkTo (.insertTextAt currentFile.uri ⟨0, 0⟩ "x") (prior? := some .appliedFromLink))

-- An edit with which something is under way from its link gives no code action edit.
/-- info: This edit is already being applied. -/
#guard_msgs in run_cmd do
  logCodeActionEdit (← linkTo (.insertTextAt currentFile.uri ⟨0, 0⟩ "x") (progress := .applying))

/-- info: This edit is already being handled in the editor preview. -/
#guard_msgs in run_cmd do
  logCodeActionEdit
    (← linkTo (.insertTextAt currentFile.uri ⟨0, 0⟩ "x") (progress := .inEditorPreview))

-- An edit to the text of another file cannot be a code action yet.
-- TODO: remove this refusal when lean4#17154 lands
/--
info: This edit cannot currently be applied as a code action, since it changes the text of files other than the current document. This limitation will be lifted soon.
-/
#guard_msgs in run_cmd do
  logCodeActionEdit (← linkTo (.insertTextAt "file:///d/a.txt" ⟨0, 0⟩ "x"))

-- The same goes for one in `changes?`, which would be copied to `documentChanges?` to be confirmed.
/--
info: This edit cannot currently be applied as a code action, since it changes the text of files other than the current document. This limitation will be lifted soon.
-/
#guard_msgs in run_cmd do
  let changes := (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///d/a.txt"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "x" }] : Array TextEdit)
  logCodeActionEdit (← linkTo { changes? := changes } (prior? := some .appliedFromLink))

-- A code action can be offered without a link, or with the state of a link which is kept.
/--
info: Insert x, offered at "ref": {"documentChanges":
 [{"textDocument": {"version": 0, "uri": "file:///d/Doc.lean"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]}]}
---
info: Insert y, offered at "ref": This edit is already being applied.
-/
#guard_msgs in run_cmd withEnableInfoTree true do
  let ref := Syntax.mkStrLit "ref"
  -- Record no baseline, since it would be of this file rather than of `currentFile`.
  let confirmCfg : ConfirmConfig := { ifDependenciesChanged := false }
  pushEditCodeAction (.insertTextAt currentFile.uri ⟨0, 0⟩ "x") ref "Insert x"
    (confirmCfg := confirmCfg)
  let link ← EditLinkData.new (.insertTextAt currentFile.uri ⟨0, 0⟩ "y")
    (confirmCfg := confirmCfg)
  link.pushCodeAction ref "Insert y"
  link.progress.set .applying
  for tree in ← getInfoTrees do
    let .node (.ofCustomInfo { stx, value }) _ := tree | continue
    let some { link, title } := value.get? EditCodeActionInfo | continue
    let result ← match ← link.codeActionEdit vscodeCaps currentFile title with
      | .ok edit => pure (toString (toJson edit))
      | .error reason => pure reason
    logInfo m!"{title}, offered at {stx}: {result}"

-- A lazy edit is computed when the code action is chosen, and checked as an eager one is.
/--
info: {"documentChanges":
 [{"textDocument": {"version": 0, "uri": "file:///d/Doc.lean"},
   "edits":
   [{"range":
     {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
     "newText": "x"}]}]}
-/
#guard_msgs in run_cmd do
  let edit : WorkspaceEdit := .insertTextAt currentFile.uri ⟨0, 0⟩ "x"
  logCodeActionEdit (← linkFrom (.lazy { run := fun _ _ => pure (.ok edit) } none))

/-- info: Could not compute the edit: boom -/
#guard_msgs in run_cmd do
  logCodeActionEdit (← linkFrom (.lazy { run := fun _ _ => pure (.error "boom") } none))

meta def precomputedLink : IO EditLinkData :=
  let insert (text : String) : CheckableWorkspaceEdit :=
    WorkspaceEdit.insertTextAt currentFile.uri ⟨0, 1⟩ text
  let again (fileMap? : Option FileMap) :=
    insert s!"again from {(fileMap?.map (·.source.replace "\n" "")).getD "nothing"}"
  linkFrom (.lazy { run := fun _ fileMap? => pure (.ok (again fileMap?)) } (some (insert "made")))

meta def logInserted (link : EditLinkData) (currentFile : DocumentMeta := currentFile) :
    CommandElabM Unit := do
  match ← link.codeActionEdit vscodeCaps currentFile "Title" with
  | .ok edit => logInfo m!"{edit.textEdits.map (·.2.newText)}"
  | .error reason => logInfo reason

-- An edit computed when the link was made is used while what it depends on is as it was.
/-- info: [made] -/
#guard_msgs in run_cmd do logInserted (← precomputedLink)

-- Otherwise it is computed again, from the current document as it is now: here, its first line
-- has changed.
/-- info: [again from changed] -/
#guard_msgs in run_cmd do
  logInserted (← precomputedLink) { currentFile with text := .ofString "changed\n" }
