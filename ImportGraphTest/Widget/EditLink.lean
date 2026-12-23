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

/-- A link to the edit from `source`, made from `currentFile`, whose edit was applied before as
`prior?` says, and with which `progress` is under way. -/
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
  match ← codeActionEdit caps currentFile link "Title" with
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
info: This edit cannot be applied as a code action, since it changes the text of files other than the current document; click its link instead.
-/
#guard_msgs in run_cmd do
  logCodeActionEdit (← linkTo (.insertTextAt "file:///d/a.txt" ⟨0, 0⟩ "x"))

-- The same goes for one in `changes?`, which would be copied to `documentChanges?` to be confirmed.
/--
info: This edit cannot be applied as a code action, since it changes the text of files other than the current document; click its link instead.
-/
#guard_msgs in run_cmd do
  let changes := (∅ : Std.TreeMap DocumentUri TextEditBatch).insert "file:///d/a.txt"
    (#[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "x" }] : Array TextEdit)
  logCodeActionEdit (← linkTo { changes? := changes } (prior? := some .appliedFromLink))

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

/-- A lazy link from `currentFile` whose edit, computed when the link was made, inserts `made`
within its first line, and which, computed again, inserts `again from ` and the text it is computed
from (with its line breaks removed) there. -/
meta def precomputedLink : IO EditLinkData :=
  let insert (text : String) : CheckableWorkspaceEdit :=
    WorkspaceEdit.insertTextAt currentFile.uri ⟨0, 1⟩ text
  let again (fileMap? : Option FileMap) :=
    insert s!"again from {(fileMap?.map (·.source.replace "\n" "")).getD "nothing"}"
  linkFrom (.lazy { run := fun _ fileMap? => pure (.ok (again fileMap?)) } (some (insert "made")))

/-- Logs the text which the code action edit of `link`, chosen from `currentFile`, inserts. -/
meta def logInserted (link : EditLinkData) (currentFile : DocumentMeta := currentFile) :
    CommandElabM Unit := do
  match ← codeActionEdit vscodeCaps currentFile link "Title" with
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

/-! ## Manual checks

Click the links in the infoview, in order. They edit files in `.lake/edit-link-demo/`; to start
over, delete that directory and restart this file. Unless a link says otherwise, once its edit is
applied, the editor opens the files which the edit left unsaved, and then shows the start of the
edit's first change (`RevealLocation.firstEdit`). Expected outcomes:

1. Creates `new.txt`. The icon turns into a check mark, and the link stays clickable: clicking it
   again shows the warning "`new.txt` already exists." (refusing to overwrite comes before asking
   whether to apply the edit again).
2. Does not overwrite `new.txt`: shows the warning "`new.txt` already exists.", with no way to
   apply it anyway. (The editor is not asked.)
3. Asks to confirm replacing the first line of `existing.txt` (which `#edit_link_demo` creates):
   "This edit ignores any unsaved changes to `existing.txt`." `[apply anyway]` replaces it, and
   shows it. **Experiment:** record whether VS Code leaves the change unsaved.
4. Asks to confirm inserting into `new.txt`, which did not exist when the link was made: "`new.txt`
   has been created since this link was made." (if link 1 was clicked). An insertion at the top of
   a file lands there, whatever unsaved changes the file has, so it asks nothing else.
5. Inserts a line at the top of `new.txt` without asking
   (`confirmCfg := { ifDependenciesChanged := false, ifDependsOnPossiblyUnsavedFiles := false }`).
6. The same, but VS Code asks for confirmation (`requireConfirmation`). Cancel the first time: this
   should show "The edit was not applied." Then click again and accept.
7. Creates `revealed.txt` and shows its second line (`reveal := .location …`).
8. A `new-file` codicon alone, the one for an edit which only creates a file (see
   `Lsp.WorkspaceEdit.codicon?`), with the hover text "Create icon.txt": creates `icon.txt`. While
   pending and once applied, the codicon is replaced by a spinner and then a check.
9. Text without a codicon: creates `plain.txt`. A check appears before the text once applied.
10. Appends a comment to the end of this file, without asking: it is the current document. The
    cursor moves to the comment. Click again: it asks "This edit has already been applied.", with
    `[apply anyway]` and `[cancel]`; `[cancel]` returns to the check mark. Move the cursor away from
    the message and back, or reload the infoview: the link still shows the check mark, and clicking
    it still asks. Undo the edit, type something below `#edit_link_demo` without saving, and click
    again: it asks only about having been applied, since the edit depends only on the text before
    the old end of this file. Typing *above* `#edit_link_demo` re-elaborates the command instead,
    making a new link.
11. Lazy: counts the lines of `existing.txt` on disk when clicked, and inserts the count at its top,
    after confirming: the count depends on all of `existing.txt` (`extraDependencies`), which may
    have unsaved changes. Clicking `[apply anyway]` again after saving shows a new count.
12. Lazy, failing: shows "Could not compute the edit: " followed by the error.
13. Lazy and slow (about five seconds): shows a spinner and `[cancel]`. `[cancel]` shows
    "Cancelling..." with `[stop waiting]`, then returns to the initial state, and `slow.txt` is not
    created. Letting it finish creates `slow.txt`.
14. Lazy, slow and uninterruptible (about five seconds; it never checks for interruption): after
    `[cancel]`, it stays "Cancelling..." until the computation ends, then returns to the initial
    state without creating `stuck.txt`. `[stop waiting]` returns to the initial state at once.
15. Inserts a line at the top of `existing.txt` and `other.txt`, without asking, and, if VS Code
    leaves them unsaved, opens both and then shows this file again (`reveal := .none`).
    **Experiment:** record whether VS Code keeps a tab for each, or replaces one preview tab with
    the other.
16. A link which inserts a line at the top of `new.txt`, with a codicon before it
    (`confirmInEditorDisplay?`): clicking the text applies the edit directly, and clicking the
    codicon shows VS Code's preview first. While VS Code asks, neither can be clicked, and the
    status codicon is a spinner for both.
    **Experiment:** the second widget, after it, shows the same link. While VS Code asks, clicking
    it says "This edit is already being applied." Once the edit has been applied from either
    widget, clicking either asks "This edit has already been applied." The other shows the check
    mark only once it is mounted again, e.g. after moving the cursor away from the message and back.
17. With the cursor on `#edit_link_demo`, the quick fix "Append a comment (link 17)" appends a
    comment to the end of this file. Move the cursor to the message and back: link 17 shows a check
    mark, with "Edit requested as code action" on hover. Choosing the quick fix again opens VS
    Code's preview, which says "This edit has already been requested as a code action."
    **Experiment:** record whether merely highlighting the quick fix in the menu already marks it as
    chosen.
18. With the cursor on `#edit_link_demo`, the quick fix "Insert into existing.txt (link 18)"
    shows a warning that it cannot be applied as a code action, and changes nothing.
19. Lazy: the link, and the quick fix "Append the time (link 19)" on `#edit_link_demo`, each append
    a comment to the end of this file, saying when the edit was computed.
20. Lazy, computed when the link is made (`computeNow := true`): shows the codicon of the edit it
    computed (a single-file edit) at once. Clicked while `existing.txt` is as it was, it inserts the
    line count computed then; after `existing.txt` changes on disk (e.g. by link 11), it counts
    again when clicked. (It depends on all of `existing.txt` through `extraDependencies`.)
-/

elab "#edit_link_demo" : command => liftCoreM do
  let dir := (← IO.currentDir) / ".lake" / "edit-link-demo"
  IO.FS.createDirAll dir
  for file in ["existing.txt", "other.txt"] do
    unless ← (dir / file).pathExists do
      IO.FS.writeFile (dir / file) "existing\n"
  let newTxt := System.Uri.pathToUri (dir / "new.txt")
  let existingTxt := System.Uri.pathToUri (dir / "existing.txt")
  let revealedTxt := System.Uri.pathToUri (dir / "revealed.txt")
  let insert uri := WorkspaceEdit.insertTextAt uri ⟨0, 0⟩ "inserted at the top\n"
  let replaceFirstLine (uri : DocumentUri) : WorkspaceEdit := { documentChanges? := some #[.edit {
    textDocument := { uri, version? := none }
    edits := #[{ range := ⟨⟨0, 0⟩, ⟨1, 0⟩⟩
                 newText := "replaced the first line\n" }] }] }
  let fileMap ← getFileMap
  let thisFile ← DocumentUri.approxOfFileName (← getFileName)
  let endOfThisFile := fileMap.utf8PosToLspPos fileMap.source.rawEndPos
  -- Two widgets for the same link (see 16 below).
  let link16 ← EditLinkData.new (insert newTxt)
    (confirmCfg := { ifDependsOnPossiblyUnsavedFiles := false })
  let msgs := [
    ← editLink (.createFile newTxt "created\n") "Create new.txt",
    ← editLink (.createFile newTxt "overwritten!\n") "Create new.txt again",
    ← editLink (replaceFirstLine existingTxt) "Replace the first line of existing.txt",
    ← editLink (insert newTxt) "Insert into new.txt",
    ← editLink (insert newTxt) "Insert into new.txt (unchecked)"
      (confirmCfg := { ifDependenciesChanged := false, ifDependsOnPossiblyUnsavedFiles := false }),
    ← editLink ((insert newTxt).requireConfirmation "Insert into new.txt")
      "Insert into new.txt (unchecked, VS Code confirms)"
      (confirmCfg := { ifDependenciesChanged := false, ifDependsOnPossiblyUnsavedFiles := false }),
    ← editLink (.createFile revealedTxt "revealed\nsecond line\n")
      "Create revealed.txt and show its second line"
      (reveal := .location { uri := revealedTxt, range := ⟨⟨1, 0⟩, ⟨1, 0⟩⟩ }),
    ← editLink (.createFile (System.Uri.pathToUri (dir / "icon.txt")) "icon\n")
      { content := .iconOnly, hoverText := "Create icon.txt" },
    ← editLink (.createFile (System.Uri.pathToUri (dir / "plain.txt")) "plain\n")
      (.text "Create plain.txt" (hasIcon := false)),
    ← editLink (.insertTextAt thisFile endOfThisFile "\n-- appended by link 10\n")
      "Append a comment to this file",
    ← lazyEditLink (display := "Insert the line count of existing.txt (lazy)") do
      let lines := (← IO.FS.lines (dir / "existing.txt")).size
      return {
        toWorkspaceEdit := .insertTextAt existingTxt ⟨0, 0⟩ s!"{lines} lines when clicked\n"
        extraDependencies := #[(existingTxt, .whole)] },
    ← lazyEditLink (display := "Fail to compute an edit (lazy)") do
      throwError "this edit cannot be computed",
    ← lazyEditLink (display := "Create slow.txt slowly (lazy)") do
      for _ in [0:50] do
        IO.sleep 100
        Core.checkSystem "edit link demo"
      return WorkspaceEdit.createFile (System.Uri.pathToUri (dir / "slow.txt")) "slow\n",
    ← lazyEditLink (display := "Create stuck.txt slowly, uninterruptibly (lazy)") do
      IO.sleep 5000
      return WorkspaceEdit.createFile (System.Uri.pathToUri (dir / "stuck.txt")) "stuck\n",
    ← editLink (insert existingTxt ++ insert (System.Uri.pathToUri (dir / "other.txt")))
      "Insert into existing.txt and other.txt, staying here" (reveal := .none),
    m!"{← link16.widget { content := "Insert into new.txt"
                          confirmInEditorDisplay? := some { side := .before } }} \
      {← link16.widget (.text "(the same link)" (hasIcon := false))}",
    ← editLink (.insertTextAt thisFile endOfThisFile "\n-- appended by link 17\n")
      "Append a comment to this file (also a quick fix here)"
      (codeAction? := some { ref := ← getRef, title := "Append a comment (link 17)" }),
    -- TODO: remove the refusal from this link's text and from step 18 when lean4#17154 lands
    ← editLink (insert existingTxt) "Insert into existing.txt (its quick fix refuses)"
      (codeAction? := some { ref := ← getRef, title := "Insert into existing.txt (link 18)" }),
    ← lazyEditLink (display := "Append the time to this file (lazy, also a quick fix here)")
      (codeAction? := some { ref := ← getRef, title := "Append the time (link 19)" }) do
      let comment := s!"\n-- appended by link 19, {← IO.monoMsNow} ms after an arbitrary moment\n"
      return WorkspaceEdit.insertTextAt thisFile endOfThisFile comment,
    ← lazyEditLink (display := "Insert the line count of existing.txt (computed now)")
      (computeNow := true) do
      let lines := (← IO.FS.lines (dir / "existing.txt")).size
      return {
        toWorkspaceEdit := .insertTextAt existingTxt ⟨0, 0⟩ s!"{lines} lines\n"
        extraDependencies := #[(existingTxt, .whole)] },
  ]
  logInfo m!"{m!"\n".joinSep msgs}"

#edit_link_demo

-- Without a command here, appending to this file would elaborate `#edit_link_demo` again, and so
-- make new links.
/-! Comments appended by the links go below. -/
