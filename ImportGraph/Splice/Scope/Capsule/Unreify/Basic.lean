/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Lean.Message
public import ImportGraph.Splice.Scope.Capsule.Command

/-! # Shared utilities for unreifying scope capsules -/

public section

open ImportGraph Lean Elab Command

namespace ImportGraph.Splice.Scope

-- `elabObservingMessages` on an optional command, returning it if it was kept.
def elabObservingMessages? {k} (cmd? : Option (TSyntax k))
    (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Option (TSyntax k) × Array Message) := do
  let some cmd := cmd? | return (none, #[])
  let (kept, msgs) ← elabObservingMessages cmd resetThreshold
  return (if kept then cmd? else none, msgs)

end ImportGraph.Splice.Scope
