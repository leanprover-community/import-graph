module

public meta import ImportGraph.Widget.EditLink
public meta import ImportGraphTest.Demo.Basic
public import Lean.Elab.Command

/-!
# Demos of `editLink`

`EditLink.md`, next to this file, says what to do with these and what to expect. To see the links,
comment out the next command.
-/

set_option demo.noisy false

open ImportGraph Widget Lean Elab Command Lsp ImportGraphTest.Demo

/-! ## Applying an edit -/

/-! ### Create a file -/

/-- info: [apply] Create created.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/created.txt"
  logInfo (← editLink (.createFile file "created\n") "Create created.txt")

/-! ### Never overwrite a file -/

/-- info: [apply] Create occupied.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/occupied.txt" "already here\n"
  logInfo (← editLink (.createFile file "overwritten!\n") "Create occupied.txt")

/-! ### Insert into another file -/

/-- info: [apply] Insert into other.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/other.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") "Insert into other.txt")

/-! ### Apply again without asking -/

/-- info: [apply] Insert into repeated.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/repeated.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") "Insert into repeated.txt"
    (confirmCfg := { ifAlreadyApplied := false }))

/-! ### Edit the current file -/

/-- info: [apply] Append a comment to this file -/
#demo in
run_cmd liftCoreM do
  logInfo (← editLink (← appendToThisFile "\n-- appended\n") "Append a comment to this file")

/-! ### Edit using `changes?` -/

/-- info: [review] [apply] Insert into changes.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/changes.txt" "original\n"
  let edits : TextEditBatch := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := "inserted\n" }]
  let edit : WorkspaceEdit := { changes? := some <| (∅ : Std.TreeMap ..).insert file edits }
  logInfo (← editLink edit (.confirming "Insert into changes.txt"))

/-! ## Where the cursor goes -/

/-! ### To a given location -/

/-- info: [apply] Create revealed.txt and select a word -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/revealed.txt"
  logInfo (← editLink (.createFile file "first line\nsecond line\n")
    "Create revealed.txt and select a word"
    (reveal := .location { uri := file, range := ⟨⟨1, 0⟩, ⟨1, 6⟩⟩ }))

/-! ### Nowhere -/

/-- info: [apply] Insert into two files and stay here -/
#demo in
run_cmd liftCoreM do
  let one ← demoFile "edit-link/one.txt" "original\n"
  let two ← demoFile "edit-link/two.txt" "original\n"
  let edit : WorkspaceEdit :=
    .insertTextAt one ⟨0, 0⟩ "inserted\n" ++ .insertTextAt two ⟨0, 0⟩ "inserted\n"
  logInfo (← editLink edit "Insert into two files and stay here" (reveal := .none))

/-! ## How the link looks -/

/-! ### Icons -/

/--
info: [apply] Create a file
[apply] Delete a file
[apply] Rename a file
[apply] Change a file
[apply] Change two files
[apply] Create a file (with another icon)
-/
#demo in
run_cmd liftCoreM do
  let file (name : String) := demoFile s!"edit-link/icons/{name}.txt" "original\n"
  let new (name : String) := demoFile s!"edit-link/icons/{name}.txt"
  let insert (file : DocumentUri) := WorkspaceEdit.insertTextAt file ⟨0, 0⟩ "inserted\n"
  let delete : WorkspaceEdit :=
    { documentChanges? := some #[.delete { uri := ← file "deleted" }] }
  let rename : WorkspaceEdit :=
    { documentChanges? := some #[.rename { oldUri := ← file "old", newUri := ← new "new" }] }
  logInfo m!"{← editLink (.createFile (← new "created")) "Create a file"}\n\
    {← editLink delete "Delete a file"}\n\
    {← editLink rename "Rename a file"}\n\
    {← editLink (insert (← file "changed")) "Change a file"}\n\
    {← editLink (insert (← file "changed1") ++ insert (← file "changed2")) "Change two files"}\n\
    {← editLink (.createFile (← new "beaker"))
      { content := "Create a file (with another icon)", iconOverride? := "beaker" }}"

/-! ### Only an icon -/

/-- info: [apply] -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/icon.txt"
  logInfo (← editLink (.createFile file "icon\n")
    { content := .iconOnly, hoverText := "Create icon.txt" })

/-! ### Only text -/

/-- info: [apply] Create text.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/text.txt"
  logInfo (← editLink (.createFile file "text\n") (.text "Create text.txt" (hasIcon := false)))

/-! ## Confirming in the editor preview -/

/-! ### An edit which must be confirmed -/

/-- info: [apply] Insert into confirmed.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/confirmed.txt" "original\n"
  let edit := (WorkspaceEdit.insertTextAt file ⟨0, 0⟩ "inserted\n").requireConfirmation
    "The label" (description? := "the description")
  logInfo (← editLink edit "Insert into confirmed.txt")

/-! ### A separate button -/

/-- info: [review] [apply] Insert into button.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/button.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n")
    (.confirming "Insert into button.txt"))

/-! ### A button with text -/

/-- info: [apply] Insert into text-button.txt [review] (review) -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/text-button.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") {
    content := "Insert into text-button.txt"
    confirmInEditorDisplay? := some {
      side := .after, content := .text "(review)" (hasIcon := false)
      editorLabel? := "A label for the preview" } })

/-! ### Two labels -/

/-- info: [apply] Insert into first.txt and second.txt -/
#demo in
run_cmd liftCoreM do
  let first ← demoFile "edit-link/first.txt" "original\n"
  let second ← demoFile "edit-link/second.txt" "original\n"
  let insert (file : DocumentUri) (label : String) :=
    (WorkspaceEdit.insertTextAt file ⟨0, 0⟩ "inserted\n").annotateWith label
      { label, needsConfirmation := true }
  logInfo (← editLink (insert first "First label" ++ insert second "Second label")
    "Insert into first.txt and second.txt")

/-! ### Two links to the same edit -/

/-- info: [review] [apply] Insert into shared.txt [apply] (the same edit) -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link/shared.txt" "original\n"
  let link ← EditLinkData.new (.insertTextAt file ⟨0, 0⟩ "inserted\n")
  logInfo m!"{← link.widget (.confirming "Insert into shared.txt")} \
    {← link.widget (.text "(the same edit)" (hasIcon := false))}"

-- Without a command here, appending to this file would elaborate the last demo again, and so make
-- new links.
/-! Comments appended by the demos go below. -/
