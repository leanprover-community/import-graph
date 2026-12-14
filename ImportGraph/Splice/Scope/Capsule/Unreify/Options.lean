/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Unreify.Basic

import ImportGraph.Lean.Syntax
import ImportGraph.Splice.Scope.Capsule.Capture.Core

/-! # Unreifying options -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice.Scope

inductive UnreifyOptionResult where
  -- `msgs` are the (non-error) messages, e.g. deprecation warnings, from setting the option.
  | set (stx : TSyntax ``Parser.Command.set_option) (msgs : Array Message)
  | alreadySet
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.set_option)
    (msgs : Array Message)

def unreifyOption (key : Name) (val : DataValue) : CommandElabM UnreifyOptionResult := do
  if (← getScope).opts.find? key == some val then return .alreadySet
  let some valStx := val.toOptionValueSyntax? | return .inexpressible
  let stx ← `(Parser.Command.set_option|
    set_option $(← mkIdentFromRef key) $(valStx.toAntiquotable))
  -- Just elaborate to get all the current validation, even though we could manipulate the
  -- options directly. Warnings do not prevent the option from being set.
  let (kept, msgs) ← elabObservingMessages stx
  return if kept then .set stx msgs else .elabFailed stx msgs

structure UnreifySetOptionResult where
  setOptionCmds : Array (TSyntax ``Parser.Command.set_option) := #[]
  results : Array ((Name × DataValue) × UnreifyOptionResult) := #[]
  unwantedPreexistingOpts : Options := {}

/--
Sets each option in `tgtOpts` whose value in the current scope differs, producing and elaborating a
`set_option` command for each. Failures (e.g. unknown options, or values which cannot be written
as `set_option` syntax) are recorded in `results` rather than thrown or logged.

User options in the current scope which are not in `tgtOpts` are retained and recorded in
`unwantedPreexistingOpts`.
-/
def unreifySetOptions (tgtOpts : Options) : CommandElabM UnreifySetOptionResult := do
  let startingOpts := (← getScope).opts
  let mut results := #[]
  for (key, val) in tgtOpts do
    results := results.push ((key, val), ← unreifyOption key val)
  let setOptionCmds := results.filterMap fun
    | (_, .set stx _) => some stx
    | _ => none
  let unwantedPreexistingOpts : Options := Id.run do
    let mut opts := {}
    for (key, val) in startingOpts.toUserOptions do
      -- `contains` is enough since we will have overwritten it
      unless tgtOpts.contains key do
        opts := opts.insert key val
    return opts
  return { setOptionCmds, results, unwantedPreexistingOpts }

end ImportGraph.Splice.Scope
