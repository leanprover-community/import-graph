/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic
public import ImportGraph.Splice.Scope.Capsule.Parser

-- Public, since the `@[inline]` wrappers below use these.
public import ImportGraph.Lean.Scope
public import ImportGraph.Splice.Scope.Capsule.Capture
public import ImportGraph.Splice.Scope.Capsule.Syntax
public import ImportGraph.Splice.Scope.ActiveScopes

/-! # Scope capsules and the command state -/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

-- The active scopes in scoped environment extensions. See `Lean.Environment.activeScopes`.
@[inline] def getActiveScopes : CommandElabM NameSet :=
  return (← getEnv).activeScopes

-- The current scope, captured as a `ScopeCapsule`.
@[inline] def getScopeCapsule : CommandElabM ScopeCapsule :=
  return (← getScope).capture (← getActiveScopes)

namespace Scope

/-- Reifies aspects of the current scope into a `scopeStx` scope specification. See `scopeStx`. -/
@[inline] def reifyScope : CommandElabM (TSyntax ``scopeStx) := do
  (← getScopeCapsule).toSyntax

end Scope

end ImportGraph.Splice
