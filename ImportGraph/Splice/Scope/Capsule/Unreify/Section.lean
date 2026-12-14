/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Unreify.Basic
public import ImportGraph.Splice.Scope.Capsule.Basic.Section

import ImportGraph.Splice.Scope.Capsule.Capture.Section
import ImportGraph.Splice.Scope.Capsule.Syntax.Section

/-! # Unreifying section modifiers -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice.Scope

section header

open Parser.Command

structure UnreifySectionHeaderResult where
  newSectionCmd? : Option (TSyntax ``Parser.Command.«section») := none
  unwantedPreexistingMods : ScopeCapsule.Section := {}
  msgs : Array Message := #[]

/--
Merges the section modifiers in `ScopeCapsule.Section` with the current scope's modifiers, and produces and elaborates syntax for an (endable) section if the current one needs modification.

Any modifiers that are not specified by `tgtMods` are retained and recorded in
`unwantedPreexistingMods`.
-/
def unreifySectionHeader (tgtMods : ScopeCapsule.Section)
    (sectionName? : Option Ident := none)
    : CommandElabM UnreifySectionHeaderResult := do
  let currentMods := (← getScope).captureSections
  if tgtMods == currentMods then
    return {}
  let unwantedPreexistingMods := currentMods \ tgtMods
  let some newSectionHeader ← (tgtMods \ currentMods).toSyntax? | return { unwantedPreexistingMods }
  let sectionName? := sectionName?.bind (fun id => if id.getId.isAnonymous then none else id)
  let cmd ← `(«section»| $newSectionHeader:sectionHeader section $[$sectionName?]?)
  let (kept, msgs) ← elabObservingMessages cmd
  return { newSectionCmd? := if kept then some cmd else none, unwantedPreexistingMods, msgs }

end header

end ImportGraph.Splice.Scope
