/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Parser

import ImportGraph.Lean.Syntax
import ImportGraph.Splice.Scope.Capsule.Capture
import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Syntax.Options

/-! # Unreifying options -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

namespace Scope

inductive UnreifiedOption where
  -- `msgs` are the (non-error) messages, e.g. deprecation warnings, from setting the option.
  | set (stx : TSyntax ``Parser.Command.set_option) (msgs : Array Message)
  | alreadySet
  | inexpressible
  | elabFailed (stx : TSyntax ``Parser.Command.set_option)
    (msgs : Array Message)

def unreifyOption (key : Name) (val : DataValue) : CommandElabM UnreifiedOption := do
  if (← getScope).opts.find? key == some val then return .alreadySet
  let some valStx := val.toOptionValueSyntax? | return .inexpressible
  let stx ← `(Parser.Command.set_option|
    set_option $(← mkIdentFromRef key) $(valStx.toAntiquotable))
  -- Just elaborate to get all the current validation, even though we could manipulate the
  -- options directly. Warnings do not prevent the option from being set.
  let (kept, msgs) ← elabObservingMessages stx
  return if kept then .set stx msgs else .elabFailed stx msgs

structure UnreifiedOptions where
  setOptionCmds : Array (TSyntax ``Parser.Command.set_option) := #[]
  results : Array ((Name × DataValue) × UnreifiedOption) := #[]
  unwantedPreexistingOptions : Options := {}

end Scope

open Scope in
/--
Sets each option in `tgtOptions` whose value in the current scope differs, producing and elaborating
a `set_option` command for each. Failures (e.g. unknown options, or values which cannot be written
as `set_option` syntax) are recorded in `results` rather than thrown or logged.

User options in the current scope which are not in `tgtOptions` are retained and recorded in
`unwantedPreexistingOptions`.
-/
def Lean.Options.unreify (tgtOptions : Options) : CommandElabM UnreifiedOptions := do
  let startingOpts := (← getScope).opts
  let mut results := #[]
  for (key, val) in tgtOptions do
    results := results.push ((key, val), ← unreifyOption key val)
  let setOptionCmds := results.filterMap fun
    | (_, .set stx _) => some stx
    | _ => none
  let unwantedPreexistingOptions := Id.run do
    let mut opts := {}
    for (key, val) in startingOpts.toUserOptions do
      -- `contains` is enough since we will have overwritten it
      unless tgtOptions.contains key do
        opts := opts.insert key val
    return opts
  return { setOptionCmds, results, unwantedPreexistingOptions }

namespace Scope

-- Messages about setting each option, placed on its key in `setOptions?` if found.
def UnreifiedOptions.messages (r : UnreifiedOptions)
    (setOptions? : Option (TSyntax ``reifiedSetOptionsStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for ((key, val), res) in r.results do
    let ref? : Option Syntax := do Lean.Options.findKeySyntax? key (← setOptions?)
    match res with
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Value `{val}` cannot be written as `set_option` syntax")
    | .elabFailed _ optMsgs | .set _ optMsgs =>
      for msg in optMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
    | .alreadySet => pure ()
  return msgs

end Scope

end ImportGraph.Splice
