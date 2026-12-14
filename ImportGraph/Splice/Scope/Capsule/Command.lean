/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import ImportGraph.Splice.Scope.Capsule.Basic.Core
public import ImportGraph.Splice.Scope.Capsule.Parser

-- Public, since the `@[inline]` wrappers below use these.
public import ImportGraph.Lean.Scope
public import ImportGraph.Splice.Scope.Capsule.Capture.Core
public import ImportGraph.Splice.Scope.Capsule.Syntax.Core
public import ImportGraph.Splice.Scope.Modify

/-! # Scope capsules and the command state -/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

-- The active scopes in scoped environment extensions. See `Lean.Environment.activeScopes`.
@[inline] def getActiveScopes : CommandElabM NameSet :=
  return (← getEnv).activeScopes

-- The active scopes not implied by the current namespace and open declarations. See
-- `Lean.Environment.extraActiveScopes`.
@[inline] def getExtraActiveScopes : CommandElabM NameSet :=
  return (← getEnv).extraActiveScopes (← getCurrNamespace) (← getOpenDecls)

-- The section modifiers of the current scope.
@[inline] def getSectionScopeCapsule : CommandElabM ScopeCapsule.Section :=
  return (← getScope).captureSections

-- The current scope, captured as a `ScopeCapsule`.
@[inline] def getScopeCapsule : CommandElabM ScopeCapsule :=
  return (← getScope).capture (← getActiveScopes)

namespace Scope

/-- Reifies aspects of the current scope into a `scopeStx` scope specification. See `scopeStx`. -/
@[inline] def reifyScope : CommandElabM (TSyntax ``scopeStx) := do
  (← getScopeCapsule).toSyntax

end Scope

end ImportGraph.Splice
