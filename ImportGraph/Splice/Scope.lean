/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Lean.Syntax
public meta import ImportGraph.Lean.Name
public meta import ImportGraph.Splice.Scope.Modify
public meta import ImportGraph.Splice.Scope.Capsule.Capture.Core
public meta import ImportGraph.Splice.Scope.Capsule.Syntax.Core
public meta import Lean.Elab.BuiltinCommand
public import ImportGraph.Splice.Scope.Capsule.Parser
public meta import Lean.Meta.Tactic.TryThis
public meta import Lean.Elab.Declaration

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

section header

open Parser.Command



-- /-- Applies a `sectionHeader` syntax of the form `(@[expose])? (public)? (noncomputable)? (meta)?`
-- to the current scope, overwriting the values (rather than merging them). For instance, if `public`
-- is absent, the resulting scope now has `isPublic := false`, even if it was `true` before. -/
-- def unreifySectionHeader : TSyntax ``Parser.Command.sectionHeader → CommandElabM Unit
--   | `(Parser.Command.sectionHeader|
--       $[@[expose%$exposeTk]]? $[public%$pubTk]? $[noncomputable%$ncTk]? $[meta%$metaTk]?) => do
--       let isPublic := pubTk.isSome
--       let isMeta := metaTk.isSome
--       -- `sectionHeader` parses `expose` directly, not as an `attrInstance`.
--       let attrs : List (TSyntax ``Parser.Term.attrInstance) ←
--         if let some exposeTk := exposeTk then
--           pure [← withRef exposeTk `(Parser.Term.attrInstance| expose)] else pure []
--       let isNoncomputable := ncTk.isSome
--       modifyScope fun s => { s with isPublic, isMeta, isNoncomputable, attrs }
--   | _ => throwUnsupportedSyntax

end header

section openDecls

-- TODO: it's possible we should register namespaces if they don't exist.
-- /-- Turns reified syntax for a single `open` such as `@foo.bar` into an `OpenDecl`, activating
-- scopes as `open` would if `activateScopes := true` (the default). -/
-- def unreifyOpenDecl (openDecl : TSyntax ``reifiedOpenDecl) (activateScopes := true) :
--     CommandElabM OpenDecl :=
--   match openDecl with
--   | `(reifiedOpenDecl| @$id) => do
--     if activateScopes then activateScoped id.getId
--     return .simple id.getId []
--   | `(reifiedOpenDecl| (@$id hiding $hidden*)) => do
--     if activateScopes then activateScoped id.getId
--     return .simple id.getId <| (hidden.map (·.getId)).toList
--   | `(reifiedOpenDecl| ($id → @$decl)) =>
--     -- `open` never activates scopes in these cases. See `elabOpenDecl`.
--     return .explicit id.getId decl.getId
--   | _ => throwUnsupportedSyntax

-- /-- Turns reified syntax for `open @id ...` such as `open @foo.bar ...` into `OpenDecl`s
-- (activating scopes as appropriate) and modifies the current scope to use exactly those open
-- declarations (erasing whatever open declarations were present before). Note that the resulting
-- `openDecls` do not depend on the original `openDecls` or original scope in any way. -/
-- def unreifyOpenDecls (openDeclsStx : TSyntaxArray ``reifiedOpenDecl) : CommandElabM Unit := do
--   let openDecls ← openDeclsStx.foldlM (init := []) fun openDecls openDeclStx =>
--     return (← unreifyOpenDecl openDeclStx) :: openDecls
--   modifyScope fun s => { s with openDecls }

section openScoped

-- TODO: move

/-- `current.minus without` yields a `NameSet` containing the elements of `current` not present in
`without`. -/
@[inline] private def _root_.Lean.NameSet.minus (current without : NameSet) : NameSet :=
  if without.isEmpty then current else current.filter (!without.contains ·)

/-- The active scopes in scoped env extensions that are *not* implied by the current namespace and
open decls (as determined by the active scopes in a reference environment extension). These extra
active scopes are typically produced by `open scoped`. -/
def _root_.Lean.Elab.Command.extraActiveScopes : CommandElabM NameSet :=
  return (← getEnv).extraActiveScopes (← getCurrNamespace) (← getOpenDecls)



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

/-- Runs `x` and also returns the messages it logged. If `keepNewMessages := true`, keeps the messages produced by `x` in the monad's message log. -/
def withNewMessages (x : CommandElabM α) (keepNewMessages := true)
    : CommandElabM (α × MessageLog) := do
  let saved ← modifyGet fun s => (s.messages, { s with messages := {} })
  try
    let a ← x
    return (a, (← get).messages)
  finally
    if keepNewMessages then
      modify fun s => { s with messages := saved ++ s.messages }
    else
      modify fun s => { s with messages := saved }

def Lean.MessageLog.isEmpty (log : MessageLog) : Bool :=
  log.reported.isEmpty && log.unreported.isEmpty

open Scope

structure UnreifyOpenResult where
  newOpenCmds : Array (TSyntax ``Parser.Command.open)
  unintendedNewOpens : Array (TSyntax ``reifiedOpenDecl × List OpenDecl)
  failedOpens : Array (TSyntax ``reifiedOpenDecl × MessageData)

/-- Unreify the reified `open` syntax. This is both effectful in the sense that it actually opens the scopes it successfully opens, and returns (unthrown and unlogged) errors and messages. -/
def unreifyOpens (reifiedOpen : TSyntax ``reifiedOpenStx) : CommandElabM UnreifyOpenResult := do
  let `(reifiedOpenStx| open $decls:reifiedOpenDecl*) := reifiedOpen | throwUnsupportedSyntax
  let mut failedOpens := #[]
  let mut newOpenArgs := #[]
  let mut newOpens : Array (TSyntax ``reifiedOpenDecl × List OpenDecl) := #[]
  let mut intendedOpens := #[]
  let startingOpens ← getOpenDecls
  for decl in decls do
    let s ← get
    let some intendedOpen := Lean.OpenDecl.ofSyntax? decl | throwUnsupportedSyntax
    -- does not require the `open` to succeed:
    intendedOpens := intendedOpens.push (decl, intendedOpen)
    if (← getOpenDecls).contains intendedOpen then
      continue
    let some declStx ← intendedOpen.toRawSyntax? | throwUnsupportedSyntax -- TODO
    let (openDecls, msgs) ← do
      try
        withNewMessages <| elabOpenDecl declStx
      catch ex =>
        failedOpens := failedOpens.push (decl, ex.toMessageData)
        set s
        continue
    unless msgs.isEmpty do
      for msg in msgs.reportedPlusUnreported do
        failedOpens := failedOpens.push (decl, msg.data)
      set s
      continue
    newOpenArgs := newOpenArgs.push declStx
    newOpens := newOpens.push (decl, openDecls)
  -- Get the open declarations that were not intended and were not already open.
  let unintendedNewOpens := newOpens.filterMap fun (decl, opens) =>
    let opens := opens.filter fun o =>
      !intendedOpens.any (o == ·.2) && !startingOpens.contains o
    if opens.isEmpty then none else some (decl, opens)
  -- Collate consecutive `ident` open args into single `open $id:ident*` commands
  -- TODO: should any others get this treatment?
  let (newOpenCmds, ids) ←
    newOpenArgs.foldlM (init := (#[], #[])) fun (cmds, ids) arg => do
      if let `($id:ident) := arg then
        pure (cmds, ids.push id)
      else
        let cmds ← if ids.isEmpty then pure cmds else
          pure <| cmds.push <|← `(Parser.Command.open| open $ids*)
        let cmds := cmds.push <|← `(Parser.Command.open| open $arg)
        pure (cmds, #[])
  let newOpenCmds ← if ids.isEmpty then pure newOpenCmds else
    pure <| newOpenCmds.push <|← `(Parser.Command.open| open $ids*)
  return { unintendedNewOpens, failedOpens, newOpenCmds }

structure UnreifyOpenScopedResult where
  /-- We expect this to be a single `open scoped $id*` specifically. -/
  newOpenScopedCmd : TSyntax ``Parser.Command.open
  unintendedNewOpenScopeds : Array (Ident × NameSet)
  failedOpenScopeds : Array (Ident × MessageData)

def unreifyOpenScopeds (reifiedOpenScoped : TSyntax ``reifiedOpenScopedStx)
    : CommandElabM UnreifyOpenScopedResult := do
  let `(reifiedOpenScopedStx| open scoped $[@$ids:ident]*) := reifiedOpenScoped
    | throwUnsupportedSyntax
  let startingOpenScopes := (← getEnv).activeScopes
  let mut newOpenScopedArgs := #[]
  let mut failedOpenScopeds := #[]
  let mut newOpenScopes : Array (Ident × NameSet) := #[]
  for id in ids do
    let currentOpenScopes := (← getEnv).activeScopes
    if currentOpenScopes.contains id.getId then
      continue
    let s ← get
    let msgs ← do
      try
        (·.2) <$> (withNewMessages <| elabOpenDecl <|← `(Parser.Command.openDecl| scoped $id:ident))
      catch ex =>
        failedOpenScopeds := failedOpenScopeds.push (id, ex.toMessageData)
        set s
        continue
    unless msgs.isEmpty do
      for msg in msgs.reportedPlusUnreported do
        failedOpenScopeds := failedOpenScopeds.push (id, msg.data)
      set s
      continue
    newOpenScopes := newOpenScopes.push (id, (← getEnv).activeScopes \ currentOpenScopes)
    newOpenScopedArgs := newOpenScopedArgs.push id
  let intendedOpenScopes := ids.map (·.getId)
  -- Get the open scopes that were not intended and were not already open.
  let unintendedNewOpenScopeds := newOpenScopes.filterMap fun (id, opens) =>
    let opens := opens.filter fun o =>
      !intendedOpenScopes.contains o && !startingOpenScopes.contains o
    if opens.isEmpty then none else some (id, opens)
  return {
    unintendedNewOpenScopeds
    failedOpenScopeds
    newOpenScopedCmd := ← `(Parser.Command.open| open scoped $newOpenScopedArgs*) }

/-- Displays an `OpenDecl` as it would appear after `open`, with hoverable names. -/
def openDeclToMessageData : OpenDecl → MessageData
  | .simple ns []     => m!"{ns}"
  | .simple ns except => m!"{ns} hiding {except}"
  | .explicit id decl => m!"{id} → {MessageData.ofConstName decl (fullNames := true)}"

/-- Displays a `Scope` as a structure instance, omitting fields that hold their default values
(other than `header`). Lists are shown as stored, i.e. most recent first, and names are shown
verbatim (including macro scopes, e.g. in `varUIds`). `varDecls` is shown as the `variable` command
that would declare its binders. -/
instance : ToMessageData Scope where
  toMessageData s := Id.run do
    let mut fields : Array MessageData := #[m!"header := {repr s.header}"]
    unless s.currNamespace.isAnonymous do
      fields := fields.push m!"currNamespace := {s.currNamespace}"
    unless s.openDecls.isEmpty do
      fields := fields.push m!"openDecls := {s.openDecls.map openDeclToMessageData}"
    unless s.levelNames.isEmpty do
      fields := fields.push m!"levelNames := {s.levelNames}"
    let mut opts : Array MessageData := #[]
    for (k, v) in s.opts do
      opts := opts.push m!"{k} := {format v}"
    unless opts.isEmpty do
      fields := fields.push m!"opts := {opts}"
    unless s.varDecls.isEmpty do
      -- Binders have no pretty printer of their own, so we print them as a `variable` command.
      let cmd := mkNode ``Parser.Command.variable
        #[mkAtom "variable", mkNullNode (s.varDecls.map (·.raw))]
      fields := fields.push m!"varDecls := {cmd}"
    unless s.varUIds.isEmpty do
      fields := fields.push m!"varUIds := {s.varUIds}"
    unless s.includedVars.isEmpty do
      fields := fields.push m!"includedVars := {s.includedVars}"
    unless s.omittedVars.isEmpty do
      fields := fields.push m!"omittedVars := {s.omittedVars}"
    if s.isNoncomputable then fields := fields.push m!"isNoncomputable := true"
    if s.isPublic then fields := fields.push m!"isPublic := true"
    if s.isMeta then fields := fields.push m!"isMeta := true"
    unless s.attrs.isEmpty do
      fields := fields.push m!"attrs := {s.attrs}"
    return .bracket "{ " (.joinSep fields.toList (m!"," ++ Format.line)) " }"

elab "#show_scopes" : command => do
  logInfo m!"{← getScopes}"

namespace F.A

section A

#show_scopes


inductive SectionStackElement where
| section (n : Name)
| namespace (n : Name)

def SectionStackElement.toEndCommand [Monad m] [MonadQuotation m]
    (s : SectionStackElement) (canonical := false) : m Command :=
  match s with
  | .section .anonymous => `(command| end)
  | .section n | .namespace n => do `(command| end $(← mkIdentFromRef n canonical))

def SectionStackElement.toCommand [Monad m] [MonadQuotation m]
    (s : SectionStackElement) (canonical := false) : m Command :=
  match s with
  | .section .anonymous => `(command| section)
  | .section n => do `(command| section $(← mkIdentFromRef n canonical))
  | .namespace n => do `(command| namespace $(← mkIdentFromRef n canonical))

def currentScopeIsSection? : List Scope → Option Bool
  | [] | [_] => none
  | a :: b :: _ => a.currNamespace == b.currNamespace

def currentScopeIsAnonymousSection? : List Scope → Option Bool
  | [] | [_] => none
  | { header .. } :: _ => header.isEmpty

/-- Just the atomic current scope, not accounting for multicomponent namespaces or sections. -/
def SectionStackElement.atomicOfScopes? (scopes : List Scope) : Option SectionStackElement := do
  let scope ← scopes.head?
  let isSection ← currentScopeIsSection? scopes
  let n := .mkSimple scope.header
  return if isSection then .section n  else .namespace n

@[expose] def SectionStack := Array SectionStackElement
@[expose] def RevSectionStack := Array SectionStackElement

nonrec def SectionStack.pushNext (stack : SectionStack) (s : SectionStackElement) : SectionStack :=
  Id.run do
  let some back := stack.back? | #[s]
  match back, s with
  | .section .anonymous, s
  | s, .section .anonymous
  | .section _, .namespace _
  | .namespace _, .section _ => stack.push s
  | .section n₁, .section n₂ => stack.pop.push <| .section (n₁ ++ n₂)
  | .namespace n₁, .namespace n₂ => stack.pop.push <| .namespace (n₁ ++ n₂)

nonrec def RevSectionStack.pushPrior (stack : RevSectionStack)
    (s : SectionStackElement) : RevSectionStack :=
  Id.run do
  let some back := stack.back? | #[s]
  match back, s with
  | .section .anonymous, s
  | s, .section .anonymous
  | .section _, .namespace _
  | .namespace _, .section _ => stack.push s
  | .section n₁, .section n₂ => stack.pop.push <| .section (n₂ ++ n₁)
  | .namespace n₁, .namespace n₂ => stack.pop.push <| .namespace (n₂ ++ n₁)

def RevSectionStack.toEndCommands (s : RevSectionStack) [Monad m] [MonadQuotation m]
    : m (Array Command) := s.mapM (·.toEndCommand)

def revSectionStackWhile (p : Scope → Bool) (scopes : List Scope)
    : Option RevSectionStack × Scope × List Scope := Id.run do
  let mut revStack : RevSectionStack := #[]
  let mut scopes := scopes
  while let scope :: rest := scopes do
    if !(p scope) then
      return (some revStack, scope, rest)
    let some el := SectionStackElement.atomicOfScopes? scopes
      | return (none, scope, rest)
    revStack := revStack.pushPrior el
    scopes := rest
  return (some revStack, default, [])

def endAndEnterNsCmds (ns : Name) (scopes : List Scope) [Monad m] [MonadQuotation m]
    [MonadError m] : m (Array Command × Option Command) := do
  let nsPrefix := (scopes.head?.map (·.currNamespace) |>.getD .anonymous) ∩ ns
  let nsSuffix := ns.replacePrefix nsPrefix .anonymous
  let (revStack?, scope, _) := revSectionStackWhile (·.currNamespace == nsPrefix) scopes
  let some revStack := revStack?
    | throwError m!"Current scope is not endable, but has a namespace `{scope.currNamespace}`\
      different from the shared prefix `{nsPrefix}`."
  let nsCmd? ← if nsSuffix.isAnonymous then pure none else
    SectionStackElement.namespace nsSuffix |>.toCommand
  return (← revStack.toEndCommands, nsCmd?)

def toEntranceRawSurfaceSyntax : TSyntax ``scopeStx → CommandElabM (TSyntaxArray `command)
  | `(scopeStx| $[$sectionHeader section]?
      $[$universes]?
      $[$namespaceStx]?
      $[$opens]?
      $[$extraOpenScoped]?
      $[$setOptions]?
      $[$variables]?) => do
    let s ← get
    resetScopes
    let mut cmds := #[]
    -- Must be first: pops scopes
    if let some namespaceStx := namespaceStx then
      let `(command| namespace $ns) := namespaceStx | throwUnsupportedSyntax
      unless ns.getId.isAnonymous do
        -- Hypothetically we could also end until scopes, universes, vars are correct.
        -- Also hypothetically we could modify the declarations...
        let (ends, ns?) ← endAndEnterNsCmds ns.getId.eraseMacroScopes (← getScopes)
        ends.forM elabCommand
        cmds := cmds ++ ends
        if let some ns := ns? then
          elabCommand ns
          cmds := cmds.push ns
    if let some us := universes then
      let `(command| universe $us*) := us | throwUnsupportedSyntax
      let currentUniverses := (← getScope).levelNames
      -- TODO: fix + report
      let newUniversesAnyOrder := us.map (·.getId) |>.filter (!currentUniverses.contains ·)
        |>.map mkIdent
      let cmd ← `(command| universe $newUniversesAnyOrder*)
      elabCommand cmd
      cmds := cmds.push cmd
    if let some opens := opens then
      let result ← unreifyOpens opens
      -- TODO: log result info
    let mut sectionMods : ScopeCapsule.Section := {}
    if let some sectionHeader := sectionHeader then
      let some mods := ScopeCapsule.Section.ofSyntax? sectionHeader | throwUnsupportedSyntax
      sectionMods := mods
    let currentSectionMods := (← getScope).captureSections
    -- `sectionMods \ currentSectionMods` is to be elaborated and `currentSectionMods \ sectionMods` is to be reported. This is a general pattern
    let newSectionMods := sectionMods \ currentSectionMods
    if let some newSectionHeader ← newSectionMods.toSyntax then
      let newCmd ← `(command| $newSectionHeader:sectionHeader section)
      elabCommand newCmd
      cmds := cmds.push newCmd



    return cmds
  | _ => throwUnsupportedSyntax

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
syntax "#scope" (ppLine scopeStx)? : command

elab_rules : command
| `(#scope%$tk) => do
  let stx ← `(command| #scope%$tk $(← reifyScope))
  -- Note: we use `getRef` to expand the range on which the code action works.
  liftCoreM <| Tactic.TryThis.addSuggestion (← getRef) stx
| `(#scope%$tk $scopeStx) => do
  let scopeStx' ← withRef scopeStx reifyScope
  unless scopeStx.raw.structEq scopeStx' do
    let stx ← `(command| #scope%$tk $scopeStx')
    liftCoreM <| Meta.Tactic.TryThis.addSuggestion (← getRef) (origSpan? := (← getRef)) stx
      (diffGranularity := .word)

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
