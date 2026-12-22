/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Lsp.BasicAux

/-!
# Additional Utilities for Document URIs
-/

public section

namespace ImportGraph

/-- Normalizes the filepath underlying a URI (in the sense of roundtripping through
`fileUriToPath?`/`pathToUri`) if there is one. Otherwise, returns the URI unchanged.

Note: currently, this does not handle certain edge cases properly, such as dropping hosts, and
inheriting normalization errors from `fileUriToPath?` surrounding fragments and percent-escaping.

This is generally only needed when comparing possibly non-normalized URIs from the editor with URIs
constructed by a metaprogram, which can differ in e.g. whether characters are URL encoded. -/
def Lean.Lsp.DocumentUri.normalize (uri : Lean.Lsp.DocumentUri) :
    Lean.Lsp.DocumentUri :=
  (System.Uri.fileUriToPath? uri).elim uri System.Uri.pathToUri

/-- Compares two URIs after normalizing. See `DocumentUri.normalize`.

This is generally only needed when comparing possibly non-normalized URIs from the editor with URIs
constructed by a metaprogram, which can differ in e.g. path separators. -/
def Lean.Lsp.DocumentUri.normEq (uri uri' : Lean.Lsp.DocumentUri) : Bool :=
  normalize uri == normalize uri'

-- The URI of the file which elaboration calls `fileName` (`getFileName`), up to `normalize`.
-- Approximate: elaboration only has the name which the server derived from the URI (see
-- `Lean.Server.DocumentMeta.mkInputContext`), which has lost any host and the original escaping.
-- * The name of a `file:` URI is its path: absolute, or empty (`file://`).
-- * The name of any other URI (e.g. `untitled:Untitled-1`) is that URI, unchanged.
-- * Outside the server, the name may also be a relative path. One with a `:` is taken for a URI.
def Lean.Lsp.DocumentUri.approxOfFileName (fileName : String) : IO Lean.Lsp.DocumentUri := do
  let path : System.FilePath := fileName
  if fileName.isEmpty || path.isAbsolute then
    return System.Uri.pathToUri path
  else if fileName.contains ':' then
    return fileName
  else
    return System.Uri.pathToUri ((← IO.currentDir) / path)
