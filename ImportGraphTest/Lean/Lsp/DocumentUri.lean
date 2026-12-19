module

public meta import ImportGraph.Lean.Lsp.DocumentUri
public import Lean.Elab.Command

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
