/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Lsp.BasicAux

/-!
# Document URIs

`ImportGraph.Lean.Lsp.DocumentUri.normalize`, which puts a URI into one spelling for each file, so
that `uri.normalize` is available under `open ImportGraph`.
-/

public section

/-- `uri` in one spelling for each file it names: a `file://` URI is decoded into its path (see
`System.Uri.fileUriToPath?`) and encoded again (see `System.Uri.pathToUri`), and any other URI is
left as it is. So `file://` URIs which escape the same path differently normalize to the same URI,
and normalizing a second time changes nothing.

Only the spelling is normalized. `.` and `..` segments and symbolic links are not resolved, so the
URIs of two different paths to the same file normalize differently. The host of a `file://` URI is
dropped, as `System.Uri.fileUriToPath?` drops it. On Windows, the drive letter and the separators
are made uniform (see `System.FilePath.normalize`). -/
def _root_.ImportGraph.Lean.Lsp.DocumentUri.normalize (uri : Lean.Lsp.DocumentUri) :
    Lean.Lsp.DocumentUri :=
  (System.Uri.fileUriToPath? uri).elim uri System.Uri.pathToUri
