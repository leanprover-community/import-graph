module

public meta import ImportGraph.Lean.Lsp.DocumentUri
public meta import ImportGraph.Lean.Lsp.WorkspaceEdit
public import Lean.Elab.Command
public meta import Lean.Elab.Command

/-! # Utilities for demos to try by hand, which are also tests -/

open ImportGraph Lean Elab Command

public meta section

register_option demo.noisy : Bool := {
  defValue := true
  descr := "whether `#demo` shows messages, instead of only checking them"
}

namespace ImportGraphTest.Demo

-- Like `#guard_msgs in`, but if `demo.noisy` is true, only runs the command.
syntax (name := demo) (docComment)? "#demo" " in" ppLine command : command

elab_rules : command
  | `(command| $[$doc?:docComment]? #demo in $cmd) => do
    if demo.noisy.get (← getOptions) then elabCommand cmd
    else elabCommand (← `(command| $[$doc?:docComment]? #guard_msgs in $cmd))

-- The URI of the file `name` in `.lake/demo/`. Its contents are reset to `contents?`, or else the
-- file is deleted, so that elaborating a demo again starts it over.
def demoFile (name : String) (contents? : Option String := none) : IO Lsp.DocumentUri := do
  let path := (← IO.currentDir) / ".lake" / "demo" / name
  if let some dir := path.parent then IO.FS.createDirAll dir
  match contents? with
  | some contents => IO.FS.writeFile path contents
  | none => if ← path.pathExists then IO.FS.removeFile path
  return System.Uri.pathToUri path

-- An edit which appends `text` to the current file.
def appendToThisFile (text : String) : CoreM Lsp.WorkspaceEdit := do
  let fileMap ← getFileMap
  let endOfFile := fileMap.utf8PosToLspPos fileMap.source.rawEndPos
  return .insertTextAt (← Lsp.DocumentUri.approxOfFileName (← getFileName)) endOfFile text

end ImportGraphTest.Demo
