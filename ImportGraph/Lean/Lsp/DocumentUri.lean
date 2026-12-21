/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Data.Lsp.BasicAux

/-!
# Additional utilities for Document URIs
-/

public section

namespace ImportGraph

/-- Normalizes the filepath underlying a URI (in the sense of `System.Filepath.normalize`) if there
is one. Otherwise, returns the URI unchanged.

This is generally only needed when comparing possibly non-normalized URIs from the editor with URIs
constructed by a metaprogram, which can differ in e.g. path separators. -/
def Lean.Lsp.DocumentUri.normalize (uri : Lean.Lsp.DocumentUri) :
    Lean.Lsp.DocumentUri :=
  (System.Uri.fileUriToPath? uri).elim uri System.Uri.pathToUri

/-- Compares two URIs after normalizing. See `DocumentUri.normalize`.

This is generally only needed when comparing possibly non-normalized URIs from the editor with URIs
constructed by a metaprogram, which can differ in e.g. path separators. -/
def Lean.Lsp.DocumentUri.normEq (uri uri' : Lean.Lsp.DocumentUri) : Bool :=
  normalize uri == normalize uri'
