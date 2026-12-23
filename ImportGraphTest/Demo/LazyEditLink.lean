module

public meta import ImportGraph.Widget.EditLink
public meta import ImportGraphTest.Demo.Basic
public import Lean.Elab.Command

/-!
# Demos of `lazyEditLink`

`LazyEditLink.md`, next to this file, says what to do with these and what to expect. To see the
links, comment out the next command.
-/

set_option demo.noisy false

open ImportGraph Widget Lean Elab Command Lsp ImportGraphTest.Demo

/-! ## Computing the edit when the link is clicked -/

/-! ### Read a file -/

-- The file has one line when the link is made, but three when it is clicked.
/-- info: [apply] Insert the number of lines of three.txt into count.txt -/
#demo in
run_cmd liftCoreM do
  let source ← demoFile "lazy-edit-link/three.txt" "one\n"
  let target ← demoFile "lazy-edit-link/count.txt" "original\n"
  let some path := System.Uri.fileUriToPath? source | return
  logInfo (← lazyEditLink (display := "Insert the number of lines of three.txt into count.txt") do
    return WorkspaceEdit.insertTextAt target ⟨0, 0⟩ s!"{(← IO.FS.lines path).size} lines\n")
  discard <| demoFile "lazy-edit-link/three.txt" "one\ntwo\nthree\n"

/-! ### Fail -/

/-- info: [apply] Fail -/
#demo in
run_cmd liftCoreM do
  logInfo (← lazyEditLink (display := "Fail") do throwError "this demo always fails")

/-! ## Cancelling the computation -/

/-! ### A slow computation -/

/-- info: [apply] Create slow.txt, slowly -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "lazy-edit-link/slow.txt"
  logInfo (← lazyEditLink (display := "Create slow.txt, slowly") do
    for _ in [0:50] do
      IO.sleep 100
      Core.checkSystem "demo"
    return WorkspaceEdit.createFile file "slow\n")

/-! ### A computation which cannot be interrupted -/

/-- info: [apply] Create stuck.txt, slowly -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "lazy-edit-link/stuck.txt"
  logInfo (← lazyEditLink (display := "Create stuck.txt, slowly") do
    IO.sleep 5000
    return WorkspaceEdit.createFile file "stuck\n")

/-! ## Also computing the edit when the link is made -/

/-! ### Nothing changed -/

/-- info: [apply] Insert into unchanged.txt -/
#demo in
run_cmd liftCoreM do
  let source ← demoFile "lazy-edit-link/unchanged-source.txt" "original\n"
  let target ← demoFile "lazy-edit-link/unchanged.txt" "original\n"
  let count ← IO.mkRef 0
  logInfo (← lazyEditLink (display := "Insert into unchanged.txt") (computeNow := true)
      (confirmCfg := { ifDependsOnPossiblyUnsavedFiles := false }) do
    let n ← count.modifyGet fun n => (n + 1, n + 1)
    return {
      toWorkspaceEdit := .insertTextAt target ⟨0, 0⟩ s!"computation {n}\n"
      extraDependencies := #[(source, .whole)] })

/-! ### A dependency changed -/

/-- info: [apply] Insert into recomputed.txt -/
#demo in
run_cmd liftCoreM do
  let source ← demoFile "lazy-edit-link/changed-source.txt" "original\n"
  let target ← demoFile "lazy-edit-link/recomputed.txt" "original\n"
  let count ← IO.mkRef 0
  logInfo (← lazyEditLink (display := "Insert into recomputed.txt") (computeNow := true)
      (confirmCfg := { ifDependsOnPossiblyUnsavedFiles := false }) do
    let n ← count.modifyGet fun n => (n + 1, n + 1)
    return {
      toWorkspaceEdit := .insertTextAt target ⟨0, 0⟩ s!"computation {n}\n"
      extraDependencies := #[(source, .whole)] })
  discard <| demoFile "lazy-edit-link/changed-source.txt" "changed\n"

/-! ## As a quick fix -/

/-! ### Compute the edit when the quick fix is chosen -/

/-- info: [apply] Append a comment -/
#demo in
run_cmd liftCoreM do
  let count ← IO.mkRef 0
  logInfo (← lazyEditLink (display := "Append a comment")
      (codeAction? := some { ref := ← getRef, title := "Append a comment (quick fix)" }) do
    let n ← count.modifyGet fun n => (n + 1, n + 1)
    return (← appendToThisFile s!"\n-- computation {n}\n" : WorkspaceEdit))

-- Without a command here, appending to this file would elaborate the last demo again, and so make
-- new links.
/-! Comments appended by the demos go below. -/
