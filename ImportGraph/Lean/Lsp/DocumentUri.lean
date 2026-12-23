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
@[inline] def Lean.Lsp.DocumentUri.normEq (uri uri' : Lean.Lsp.DocumentUri) : Bool :=
  normalize uri == normalize uri'

/-- Attempts to infer the document's URI from the result of `← getFileName`. This therefore is an
approximate inverse to the naming in `Lean.Server.DocumentMeta.mkInputContext`.

We assume the following about `Lean.Server.DocumentMeta.mkInputContext` in our inversion of it:

* The name produced from a `file://<path>` URI is `<path>`, and `<path>` is absolute or empty.
  (Note that neovim creates empty `<path>`s for untitled files.)
* Any other URI (e.g. `untitled:Untitled-1`, such as created by VS Code) produces just that URI as
  the file name verbatim. (We assume any file name containing `:` is of this form.)
* Outside the server, the name may also be a relative path. We use `IO` to get the current
  directory in this case to make the URI absolute. -/
def Lean.Lsp.DocumentUri.approxOfFileName (fileName : String) : IO Lean.Lsp.DocumentUri := do
  let path : System.FilePath := fileName
  if fileName.isEmpty || path.isAbsolute then
    return System.Uri.pathToUri path
  else if fileName.contains ':' then
    return fileName
  else
    return System.Uri.pathToUri ((← IO.currentDir) / path)
