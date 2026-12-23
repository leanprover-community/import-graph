module

public meta import ImportGraph.Widget.EditLink
public meta import ImportGraphTest.Demo.Basic
public import Lean.Elab.Command

/-!
# Demos of the checks which edit links make before applying an edit

`EditLinkCheck.md`, next to this file, says what to do with these and what to expect. To see the
links, comment out the next command.

Most of these demos change a file right after making a link which depends on it.
-/

set_option demo.noisy false

open ImportGraph Widget Lean Elab Command Lsp ImportGraphTest.Demo

meta def replaceSecondLine (file : DocumentUri) : WorkspaceEdit :=
  .ofTextDocumentEdit {
    textDocument := { uri := file, version? := none }
    edits := #[{ range := ⟨⟨1, 0⟩, ⟨2, 0⟩⟩, newText := "replaced\n" }] }

/-! ## Files which changed after the link was made -/

/-! ### The edited line changed -/

/-- info: [apply] Replace the second line of changed.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/changed.txt" "one\ntwo\nthree\n"
  logInfo (← editLink (replaceSecondLine file) "Replace the second line of changed.txt"
    (confirmCfg := { ifDependsOnPossiblyUnsavedFiles := false }))
  discard <| demoFile "edit-link-check/changed.txt" "one\nnot two\nthree\n"

/-! ### Another line changed -/

/-- info: [apply] Replace the second line of elsewhere.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/elsewhere.txt" "one\ntwo\nthree\n"
  logInfo (← editLink (replaceSecondLine file) "Replace the second line of elsewhere.txt"
    (confirmCfg := { ifDependsOnPossiblyUnsavedFiles := false }))
  discard <| demoFile "edit-link-check/elsewhere.txt" "one\ntwo\nnot three\n"

/-! ### The file was created -/

/-- info: [apply] Insert into created.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/created.txt"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") "Insert into created.txt")
  discard <| demoFile "edit-link-check/created.txt" "original\n"

/-! ### The file was deleted -/

/-- info: [apply] Insert into deleted.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/deleted.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") "Insert into deleted.txt")
  discard <| demoFile "edit-link-check/deleted.txt"

/-! ### The end of the current file changed -/

/--
info: [apply] Append a comment
[apply] Append another comment
-/
#demo in
run_cmd liftCoreM do
  logInfo m!"{← editLink (← appendToThisFile "\n-- appended\n") "Append a comment"}\n\
    {← editLink (← appendToThisFile "\n-- another comment\n") "Append another comment"}"

/-! ## Files which may have unsaved changes -/

/-! ### The edited file -/

/-- info: [apply] Replace the second line of unsaved.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/unsaved.txt" "one\ntwo\nthree\n"
  logInfo (← editLink (replaceSecondLine file) "Replace the second line of unsaved.txt")

/-! ## Files which the edit only relies on -/

/-! ### An extra dependency changed -/

/-- info: [apply] Copy source.txt to target.txt -/
#demo in
run_cmd liftCoreM do
  let source ← demoFile "edit-link-check/source.txt" "source\n"
  let target ← demoFile "edit-link-check/target.txt" "target\n"
  let edit : CheckableWorkspaceEdit := {
    toWorkspaceEdit := .insertTextAt target ⟨0, 0⟩ "source\n"
    extraDependencies := #[(source, .whole)] }
  logInfo (← editLink edit "Copy source.txt to target.txt")
  discard <| demoFile "edit-link-check/source.txt" "new source\n"

/-! ## Choosing when to ask -/

/-! ### Never ask -/

/-- info: [apply] Replace the second line of unchecked.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/unchecked.txt" "one\ntwo\nthree\n"
  logInfo (← editLink (replaceSecondLine file) "Replace the second line of unchecked.txt"
    (confirmCfg := {
      ifAlreadyApplied := false
      ifDependenciesChanged := false
      ifDependsOnPossiblyUnsavedFiles := false }))
  discard <| demoFile "edit-link-check/unchecked.txt" "one\nnot two\nthree\n"

/-! ### Leave it to the editor preview -/

/-- info: [review] [apply] Replace the second line of previewed.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-check/previewed.txt" "one\ntwo\nthree\n"
  logInfo (← editLink (replaceSecondLine file)
    (.confirming "Replace the second line of previewed.txt"))
  discard <| demoFile "edit-link-check/previewed.txt" "one\nnot two\nthree\n"

-- Without a command here, appending to this file would elaborate the last demo again, and so make
-- new links.
/-! Comments appended by the demos go below. -/
