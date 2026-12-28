/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.ActiveScopes
public import ImportGraph.Splice.Scope.Capsule.Capture
public import ImportGraph.Splice.Scope.Capsule.Syntax
public import ImportGraph.Splice.Scope.Capsule.Validate

import ImportGraph.Splice.Scope.Capsule.Parser
import ImportGraph.Tools.MinImports

/-! # Scope capsules and the command state -/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

/-- Capture the current scope as a `ScopeCapsule`. -/
@[inline] def getScopeCapsule : CommandElabM ScopeCapsule :=
  return (← getScope).capture (← getActiveScopes)

namespace Scope

/-- Reifies aspects of the current scope into a `scopeStx` scope specification. See `scopeStx`. -/
@[inline] def reifyScope : CommandElabM (TSyntax ``scopeStx) := do
  (← getScopeCapsule).toSyntax

/-- Reads a scope capsule from scope specification syntax. The resulting scope capsule is
validated, and so may not contain everything the specification demanded if it encountered errors
(which are collected in the returned array). -/
@[inline] def readScopeStx {m} [Monad m] [MonadEnv m] [MonadError m] [MonadLiftT IO m]
    (stx : TSyntax ``scopeStx) : m (ScopeCapsule × Array SpecificationError) := do
  let some capsule := ScopeCapsule.ofSyntax? stx
    | throwErrorAt stx "Malformed scope specification"
  return capsule.validate (← getEnv) (← getOptionDecls)

end Scope

end ImportGraph.Splice
