/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic.Section

import ImportGraph.Splice.Scope.Capsule.Syntax.Section
import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command

/-! # Unreifying section modifiers -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

open Parser.Command

namespace Scope

structure UnreifiedSection where
  sectionCmd? : Option (TSyntax ``Parser.Command.«section») := none
  unwantedPreexistingSection : ScopeCapsule.Section := {}
  msgs : Array Message := #[]

end Scope

open Scope in
/--
Merges the section modifiers in `ScopeCapsule.Section` with the current scope's modifiers, and produces and elaborates syntax for an (endable) section if the current one needs modification.

Any modifiers that are not specified by `tgtSection` are retained and recorded in
`unwantedPreexistingSection`.
-/
def ScopeCapsule.Section.unreify (tgtSection : ScopeCapsule.Section)
    (sectionName? : Option Ident := none)
    : CommandElabM UnreifiedSection := do
  let currentSection ← getSectionScopeCapsule
  if tgtSection == currentSection then
    return {}
  let unwantedPreexistingSection := currentSection \ tgtSection
  let some newSectionHeader ← (tgtSection \ currentSection).toSyntax?
    | return { unwantedPreexistingSection }
  let sectionName? := sectionName?.bind (fun id => if id.getId.isAnonymous then none else id)
  let cmd ← `(«section»| $newSectionHeader:sectionHeader section $[$sectionName?]?)
  let (kept, msgs) ← elabObservingMessages cmd
  return { sectionCmd? := if kept then some cmd else none, unwantedPreexistingSection, msgs }

end ImportGraph.Splice
