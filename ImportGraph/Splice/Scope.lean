/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Lean.Scope
public meta import ImportGraph.Splice.Scope.Modify
public meta import ImportGraph.Splice.Scope.Capsule.Capture.Core
public meta import ImportGraph.Splice.Scope.Capsule.Syntax.Core
public meta import ImportGraph.Splice.Scope.Capsule.Unreify.Core
public import ImportGraph.Splice.Scope.Capsule.Parser
public meta import Lean.Meta.Tactic.TryThis

/-!
# Scope manipulation tools

This module provides utilities for fully capturing the effectful parts of the current scope
(namespaces, open declarations, options, etc.) and transporting it between modules. Specifically,
it provides `#scope`, which reifies the semantically-relevant parts of the current scope into
portable syntax capturing the current scope that may be moved between files.

This is not intended to capture `section` behavior, nor is it intended to be used for user-friendly
visibility into the current scope structure. The reified scope specification is primarily intended
to be easy to act on with metaprogramming automation. In this sense it is not trying to replace
`#where`.

## TODO

- `#scope? (<scope specification>)` for producing appropriate Lean commands to integrate the given
  full scope specification with the current scope
-/

/- Note: some declarations are marked `private` despite already living in private sections. These
should stay private or be carefully considered even if the API becomes public. -/


/-!
Here's the stuff we need:

`Scope` ↦ `ScopeCapsule` ↔ ScopeCapsule.Syntax

`ScopeCapsule` (and `List Scope`?) → `Syntax`

Things we want to do using a given ScopeCapsule:
- interaction with scope state:
  - immediately set the scope to provide it
    - revert to a starting scope state afterward?
  - immediately merge with the scope?
- interaction with syntax:
  - produce syntax such that elaborating that syntax changes the scope state to one which has a scope capsule that relates in some way to our given scope capsule
  - produce syntax which reverts to a previous scope (same task?)
  - report discrepancies on reified scope capsule?



-/

public meta section

open ImportGraph Lean Meta Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice Lean

/-! ## `ScopeCapsule` ↦ reified scope syntax -/



namespace Scope


section openDecls

section openScoped

-- TODO: move

end openScoped

end openDecls

section setOption

-- /-- Overwrites the current options with those given in the `set_options ...` syntax. Elaborates
-- the option values normally, populating the infotrees for hovers. -/
-- def unreifySetOptions : TSyntax ``reifiedSetOptionsStx → CommandElabM Unit
--   | `(reifiedSetOptionsStx| set_options $keyVals:reifiedOptionKeyValue,*) => do
--   for keyVal in keyVals.getElems do
--     let `(reifiedOptionKeyValue| $id $val) := keyVal | throwUnsupportedSyntax
--     -- Note that `elabSetOption` adds to the current options.
--     let (opts, _) ← Elab.elabSetOption id val
--     modifyScope fun s => { s with opts }
--   | _ => throwUnsupportedSyntax

end setOption

section variables

-- /-- Elaborates the `variable`, `include`, and `omit` syntax in the reified variable syntax. Does
-- *not* reset the scopes first. -/
-- def unreifyVariables : TSyntax ``reifiedVariableStx → CommandElabM Unit
--   | `(reifiedVariableStx| $vars $[$included]? $[$omitted]?) => do
--       elabVariable vars
--       -- Note: we assume these are disjoint, and order of elaboration is irrelevant.
--       included.forM (elabInclude ·)
--       omitted.forM (elabOmit ·)
--   | _ => throwUnsupportedSyntax

end variables



-- TODO: restore via `ScopeCapsule.set` (see `Capsule/Modify.lean`). The parsing half is now
-- `ScopeCapsule.ofSyntax?`.
-- /-- Resets the scopes, then creates the scope described in the syntactic scope specification. By
-- default, this resets scoped environment extensions by reconstructing their initial state from
-- imported entries, but does *not* clear the exported entries. See `ScopedEnvExtension.ResetTo` for
-- other possibilities. -/
-- def unreifyScope (stx : TSyntax ``scopeStx)
--     (resetEnvExtensionsTo : ScopedEnvExtension.ResetTo := .initialState) :
--     CommandElabM Unit :=
--   match stx with
--   | `(scopeStx| $[$sectionHeader section]?
--       $[$universeStx:universe]?
--       $[$namespaceStx:namespace]?
--       $[open $openDecls:reifiedOpenDecl*]?
--       $[$openScoped:reifiedOpenScopedStx]?
--       $[$setOptions:reifiedSetOptionsStx]?
--       $[$vars]?) => do
--     resetScopes resetEnvExtensionsTo
--     sectionHeader.forM unreifySectionHeader
--     universeStx.forM (elabUniverse ·)
--     namespaceStx.forM (elabNamespace ·)
--     openDecls.forM unreifyOpenDecls
--     openScoped.forM unreifyOpenScoped
--     setOptions.forM unreifySetOptions
--     vars.forM unreifyVariables
--   | _ => throwUnsupportedSyntax

/-- Reifies aspects of the current scope into a `scopeStx` scope specification. See `scopeStx`. -/
@[inline] def reifyScope : CommandElabM (TSyntax ``scopeStx) := do
  ((← getScope).capture (← getEnv).activeScopes).toSyntax

open Scope

elab "#show_scopes" : command => do
  logInfo m!"{← getScopes}"

namespace F.A

section A

#show_scopes

/-
There are two approaches, which really would be resolved if we had good indexing/reffing.
Basically, we can unreify just the ScopeCapsule into surface syntax, or we can unreify the
reified scope capsule syntax.

Because we can convert back and forth between scope capsule and scope capsule syntax, technically we can just convert to syntax and back.

If we had good reffing or indexing with operations that respected it, maybe we could directly talk
about `Venn`s instead of `unwantedPreexisting*`.



-/

public section

/--
`#scope` reifies the current scope into syntax so that it can be transported into another file,
e.g. along with a following declaration that depends on this scope. (No use of `in` is needed.)

Copy-pasting `#scope <scope specification>` into another file, then changing `#scope` to `#scope!`,
will have the effect of resetting the scope to the given scope specification at that point. This
allows quickly jumping back and forth between different states.

`#scope` will log a try-this suggestion suggesting reified syntax that matches the current scope,
or else remain silent. If the reified scope syntax no longer matches the current scope, `#scope`
suggests an updated replacement.

NOTE: `#scope` is currently in development. Soon, `#scope?` will provide more
features for suggesting new ordinary scope syntax to merge the two scopes.
-/
syntax "#scope" (ppLine scopeStx)? (ppDedent(ppLine "in" ppLine command))? : command

elab_rules : command
| `(#scope%$tk $[in%$inTk $cmd]?) => do
  let stx ← `(command| #scope%$tk $(← reifyScope))
  -- Note: we use `getRef` to expand the range on which the code action works.
  liftCoreM <| Tactic.TryThis.addSuggestion tk stx
| `(#scope%$tk $scopeStx $[in%$inTk $cmd]?) => do
  let scopeStx' ← withRef scopeStx reifyScope
  unless scopeStx.raw.structEq scopeStx' do
    let stx ← `(command| #scope%$tk $scopeStx')
    let ref := mkNullNode #[tk, scopeStx]
    liftCoreM <| Meta.Tactic.TryThis.addSuggestion ref (origSpan? := ref) stx
      (diffGranularity := .word)

with_scope
  public meta section
  namespace ImportGraph.Splice.Scope.F.A
  open @ImportGraph @Lean @ImportGraph.Lean @Lean.Meta @ImportGraph.Lean.Elab @Lean.Elab
    @Lean.Elab.Command @ImportGraph.Lean.Elab.Command @Lean.Meta.Command @ImportGraph.Splice
    @ImportGraph.Splice.Lean @ImportGraph.Splice.Scope @ImportGraph.Lean.Elab.Command.Scope
    @Lean.Elab.Command.Scope
in
example : True :=
  trivial



/--
`#scope!` resets the current scope to the scope specification given afterwards. This includes
resetting all scoped environment extensions to their initial states, as constructed at the top of
the file.

`#scope` will suggest modifying the following scope specification to the current scope.

Note that while this does manage to preserve the exported entries for downstream files, any new
scoped entries created in this file will not be activatable after `#scope!`, even though they will
still be accessible in downstream files (if not local).
-/
syntax "#scope!" (&" new" <|> (ppLine scopeStx))? : command

elab_rules : command
| `(#scope!) => do
  let h ← liftCoreM <| MessageData.hint "You can also reset the scope using"
    #[← `(command| #scope! new)]
  logWarning m!"Expected a scope specification generated by `#scope`.{h}"
| `(#scope! new) => resetScopes
-- TODO: restore once `unreifyScope` is restored via `ScopeCapsule.set`.
-- | `(#scope! $scopeStx:scopeStx) => unreifyScope scopeStx

end
end Scope

end Splice
end ImportGraph
end

variable (x : Nat)
open scoped Std

universe u v

structure OpenDeclRef where
  openDecl : OpenDecl
  ref? : Option Syntax -- TODO: TSyntax depending on the kind of OpenDecl?

open ImportGraph Lean Elab
#scope

  universe u v
  open @ImportGraph @Lean @ImportGraph.Lean @Lean.Elab
  open scoped @Std
  variable (x : Nat)
