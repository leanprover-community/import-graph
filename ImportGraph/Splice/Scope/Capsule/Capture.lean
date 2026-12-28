/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Basic
public import ImportGraph.Splice.Scope.Capsule.Capture.SectionModifiers
public import ImportGraph.Splice.Scope.Capsule.Capture.Var

open Lean Elab Command

public section

namespace ImportGraph.Splice

open ImportGraph.Splice

-- TODO: move somewhere more scope-related? Modify?
-- TODO: find other options (max memory?) and make this extensible?
/-
Note: options set in the lakefile are commingled in the base scope with options set in the
module, so it is not easy to split them up. Though, including the lakefile options is arguably
better for transportation between libraries, so we only exclude internal or editor options.

TODO: make ignored options extensible.
-/
/-- Gets the current options after erasing the options set by Lean itself, including `Elab.async`
(only) if it has not been changed by the user from the default of `true`. Note that this includes
the options set in the lakefile.

The result should be the same in both the language server and `lake build`. -/
def Lean.Options.toUserOptions (opts : Options) : Options :=
  let opts := opts.erase `internal.cmdlineSnapshots |>.erase `Elab.inServer
  if opts.get? `Elab.async matches some true then opts.erase `Elab.async else opts

/-- Capture a `Scope` into a `ScopeCapsule`. This additionally requires the `activeScopes`, which
come from the `Environment`. -/
def Lean.Elab.Command.Scope.capture (s : Scope) (activeScopes : NameSet) : ScopeCapsule :=
  { s with
    toSectionModifiers := s.captureSectionModifiers
    activeScopes
    userOpts := s.opts.toUserOptions
    vars := s.toVars }
