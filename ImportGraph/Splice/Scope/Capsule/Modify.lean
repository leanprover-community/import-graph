module

public import ImportGraph.Splice.Scope.Capsule.Basic
public

public section

-- /-- Sets the current scope to the scope given in `ScopeCapsule`, ignoring the current scope
-- entirely. -/
-- def ScopeCapsule.set (capsule : ScopeCapsule)
--     (resetScopedTo : ScopedEnvExtension.ResetTo := .initialState) : CommandElabM Unit := do
--   resetScopes resetScopedTo
