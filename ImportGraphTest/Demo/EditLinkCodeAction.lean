module

public meta import ImportGraph.Widget.EditLink
public meta import ImportGraphTest.Demo.Basic
public import Lean.Elab.Command

/-!
# Demos of edit links which are also code actions

`EditLinkCodeAction.md`, next to this file, says what to do with these and what to expect. To see
the links, comment out the next command.
-/

set_option demo.noisy false

open ImportGraph Widget Lean Elab Command Lsp ImportGraphTest.Demo

/-! ## Applying an edit as a quick fix -/

-- These demos all change the end of this file, which is not what they are about.
meta def confirmCfg : ConfirmConfig := { ifDependenciesChanged := false }

/-! ### Choose the quick fix -/

/-- info: [apply] Append a comment -/
#demo in
run_cmd liftCoreM do
  logInfo (← editLink (← appendToThisFile "\n-- appended by a quick fix\n") "Append a comment"
    (confirmCfg := confirmCfg)
    (codeAction? := some { ref := ← getRef, title := "Append a comment (quick fix)" }))

/-! ### Choose the quick fix, then click the link -/

/-- info: [apply] Append another comment -/
#demo in
run_cmd liftCoreM do
  logInfo (← editLink (← appendToThisFile "\n-- another comment\n") "Append another comment"
    (confirmCfg := confirmCfg)
    (codeAction? := some { ref := ← getRef, title := "Append another comment (quick fix)" }))

/-! ### Click the link, then choose the quick fix -/

/-- info: [apply] Append one more comment -/
#demo in
run_cmd liftCoreM do
  logInfo (← editLink (← appendToThisFile "\n-- one more comment\n") "Append one more comment"
    (confirmCfg := confirmCfg)
    (codeAction? := some { ref := ← getRef, title := "Append one more comment (quick fix)" }))

/-! ## Edits which cannot be quick fixes yet -/

/-! ### Edit another file -/

-- TODO: remove this demo, or its refusal, when lean4#17154 lands
/-- info: [apply] Insert into other.txt -/
#demo in
run_cmd liftCoreM do
  let file ← demoFile "edit-link-code-action/other.txt" "original\n"
  logInfo (← editLink (.insertTextAt file ⟨0, 0⟩ "inserted\n") "Insert into other.txt"
    (codeAction? := some { ref := ← getRef, title := "Insert into other.txt (quick fix)" }))

-- Without a command here, appending to this file would elaborate the last demo again, and so make
-- new links.
/-! Comments appended by the demos go below. -/
