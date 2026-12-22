module

public meta import ImportGraph.Lean.Lsp.DocumentUri
public meta import Lean.Elab.Command
public meta import Lean.Server.Utils

open ImportGraph Lean Lsp

/-! ## Normalizing URIs -/

/-- `uri` normalized once and twice, which agree. -/
meta def normalizeTwice (uri : DocumentUri) : DocumentUri × DocumentUri :=
  (uri.normalize, uri.normalize.normalize)

-- Escapes which are not needed are decoded, and needed ones use uppercase hex.
/-- info: ("file:///d/Doc.lean", "file:///d/Doc.lean") -/
#guard_msgs in #eval normalizeTwice "file:///d/Doc%2Elean"

/-- info: ("file:///d/a%20b.lean", "file:///d/a%20b.lean") -/
#guard_msgs in #eval normalizeTwice "file:///d/a b.lean"

/-- info: ("file:///d/a%3Fb.lean", "file:///d/a%3Fb.lean") -/
#guard_msgs in #eval normalizeTwice "file:///d/a%3fb.lean"

/-- info: ("file:///d/%C3%A9.lean", "file:///d/%C3%A9.lean") -/
#guard_msgs in #eval normalizeTwice "file:///d/é.lean"

-- The host is dropped.
/-- info: ("file:///d/Doc.lean", "file:///d/Doc.lean") -/
#guard_msgs in #eval normalizeTwice "file://host/d/Doc.lean"

-- Other URIs are left as they are.
/-- info: ("untitled:Untitled%2D1", "untitled:Untitled%2D1") -/
#guard_msgs in #eval normalizeTwice "untitled:Untitled%2D1"

-- Paths are not resolved.
/-- info: ("file:///d/../d/Doc.lean", "file:///d/../d/Doc.lean") -/
#guard_msgs in #eval normalizeTwice "file:///d/../d/Doc.lean"

/-! ## Comparing URIs -/

/-- Whether `uri` and `uri'` are the same once normalized. -/
meta def normEq (uri uri' : DocumentUri) : Bool := uri.normEq uri'

/-- info: true -/
#guard_msgs in #eval normEq "file:///d/Doc.lean" "file:///d/Doc%2Elean"

/-- info: true -/
#guard_msgs in #eval normEq "untitled:Untitled-1" "untitled:Untitled-1"

/-- info: false -/
#guard_msgs in #eval normEq "untitled:Untitled-1" "untitled:Untitled%2D1"

/-- info: false -/
#guard_msgs in #eval normEq "file:///d/Doc.lean" "file:///d/../d/Doc.lean"

/-! ## Recovering URIs from file names -/

-- The URI of a document is recovered, up to normalization, from the name the server gives it.
/-- info: #[] -/
#guard_msgs in #eval show IO _ from
  #["file:///d/Doc.lean", "file:///d/Doc%2Elean", "file:///d/a%20b.lean",
    "file:///d/a%23b%25c.lean", "file:///d/%C3%A9.lean", "file:///d/a:b.lean",
    "file:///d/a%3Ab.lean", "file:///d/../d/x.lean", "file://host/d/x.lean",
    "file:///", "file://", "untitled:Untitled-1", "untitled:Untitled%2D1",
    "untitled:/d/New.lean", "vscode-vfs://github/a/b.lean",
    "fugitive:///d/.git//0/x.lean"].filterM fun (uri : DocumentUri) => do
      let doc : Server.DocumentMeta := { (default : Server.DocumentMeta) with uri }
      return !uri.normEq (← DocumentUri.approxOfFileName doc.mkInputContext.fileName)

-- Outside the server, names may be relative paths.
/-- info: true -/
#guard_msgs in #eval show IO _ from do
  return (← DocumentUri.approxOfFileName "d/Doc.lean") ==
    System.Uri.pathToUri ((← IO.currentDir) / "d" / "Doc.lean")
