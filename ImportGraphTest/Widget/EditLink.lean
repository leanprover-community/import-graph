module

public import ImportGraph.Widget.EditLink
public import Lean.Elab.Command

open ImportGraph Widget Lean Elab Command Lsp

/-! ## Outcomes -/

/--
info: [{"unsaved": ["file:///a.txt"], "kind": "applied"},
 {"reason": "r", "kind": "notApplied"},
 {"reason": "r", "kind": "unconfirmed"},
 {"kind": "cancelled"}]
-/
#guard_msgs in #eval toJson [ApplyEditOutcome.applied #["file:///a.txt"], .notApplied "r",
  .unconfirmed "r", .cancelled]

/-- info: true -/
#guard_msgs in #eval
  let outcomes := [ApplyEditOutcome.applied #["file:///a.txt"], .notApplied "r",
    .unconfirmed "r", .cancelled]
  outcomes.all fun o => (fromJson? (toJson o) : Except String _).toOption == some o

/-! ## Manual checks

Click the links in the infoview, in order. They edit files in `.lake/edit-link-demo/`; to start
over, delete that directory and restart this file. Expected outcomes:

1. Creates `new.txt`. The icon turns into a check mark, and the link stays clickable: clicking it
   again shows "`new.txt` already exists." (refusing to overwrite comes before asking whether to
   apply the edit again).
2. Does not overwrite `new.txt`: shows the warning "`new.txt` already exists."
   (The editor is not asked.)
3. Asks to confirm inserting into `existing.txt` (which `#edit_link_demo` creates), since unsaved
   changes to it cannot be seen. `[apply anyway]` inserts a line at the top. **Experiment:** if
   VS Code leaves the change unsaved, the widget says "Not yet saved: `existing.txt`", and clicking
   the name opens it. Record which happens.
4. Asks to confirm inserting into `new.txt`, which did not exist when the link was made: "`new.txt`
   has been created since this link was made." (if link 1 was clicked), and the unsaved
   changes concern.
5. Inserts a line at the top of `new.txt` without asking (`checkUpToDate := false`,
   `confirmUnseen := false`).
6. The same, but VS Code asks for confirmation (`requireConfirmation`). Cancel the first time: this
   should show "The edit was cancelled." Then click again and accept.
7. Creates `revealed.txt` and opens it.
8. A `new-file` codicon alone, with the hover text "Create icon.txt": creates `icon.txt`. While
   pending and once applied, the codicon is replaced by a spinner and then a check.
9. Text without a codicon: creates `plain.txt`. A check appears before the text once applied.
10. Appends a comment to the end of this file, without asking: it is the current document. Click
    again: it asks "This edit has already been applied.", with `[apply anyway]` and `[cancel]`;
    `[cancel]` returns to the check mark. Move the cursor away from the message and back, or reload
    the infoview: the link still shows the check mark, and clicking it still asks. Undo the edit, type something below `#edit_link_demo` without saving, and click
    again: it also says "`EditLink.lean` has changed in its first … lines since this link was made."
    Typing *above* `#edit_link_demo` re-elaborates the command instead, making a new link.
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
