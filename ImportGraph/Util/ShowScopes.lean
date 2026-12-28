/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import Lean.Elab.Command
public meta import ImportGraph.Lean.Scope

/-! # `#show_scopes` -/

public meta section

open Lean Elab Command

namespace ImportGraph

-- Logs the current scope stack, for debugging.
elab "#show_scopes" : command => do
  logInfo m!"{← getScopes}"

end ImportGraph
