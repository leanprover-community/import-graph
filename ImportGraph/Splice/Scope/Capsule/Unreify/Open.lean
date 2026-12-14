/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command
public import Lean.Data.OpenDecl
public import ImportGraph.Splice.Scope.Capsule.Parser

import ImportGraph.Splice.Scope.Capsule.Syntax.Open
import ImportGraph.Lean.Message
import ImportGraph.Splice.Scope.Capsule.Command
import ImportGraph.Splice.Scope.Modify

/-! # Unreifying `open`s and `open scoped`s -/

public section

open ImportGraph ImportGraph.Splice Lean Elab Command

namespace ImportGraph.Splice

-- Runs `f` on the suffixes of `n`, shortest first, and returns the first `some`.
-- E.g. for `a.b.c`, tries `c`, then `b.c`, then `a.b.c`.
private def Lean.Name.findSomeSuffixM? {m} [Monad m] (n : Name) (f : Name → m (Option α)) :
    m (Option α) := do
  let mut suffix := Name.anonymous
  for cmpt in n.componentsRev do
    suffix := cmpt ++ suffix
    if let some a ← f suffix then return some a
  return none

namespace Scope

inductive UnreifiedOpenDecl where
  -- `msgs` are the (non-error) messages, e.g. deprecation warnings, from opening.
  | opened (newOpenArg : TSyntax ``Parser.Command.openDecl) (newOpenDecls : List OpenDecl)
    (msgs : Array Message)
  | alreadyOpen
  | unknownNamespace (ns : Name)
  -- No `open` syntax produces this `OpenDecl`.
  | inexpressible
  | elabFailed (newOpenArg : TSyntax ``Parser.Command.openDecl)
    (msgs : Array Message)
  -- Even `_root_.ns` did not open exactly this `OpenDecl` plus allowed ones.
  | unexpectedOpens (newOpenArg : TSyntax ``Parser.Command.openDecl)
    (newOpenDecls : List OpenDecl)

-- Whether the `OpenDecl` is open afterwards, as intended.
def UnreifiedOpenDecl.isSuccess : UnreifiedOpenDecl → Bool
  | .opened .. | .alreadyOpen => true
  | .unknownNamespace .. | .inexpressible | .elabFailed .. | .unexpectedOpens .. => false

end Scope

open Scope in
-- Opening `o` may also open `OpenDecl`s satisfying `alsoAllowed`, or ones which are already open.
def Lean.OpenDecl.unreify (o : OpenDecl) (alsoAllowed : OpenDecl → Bool := fun _ => false) :
    CommandElabM UnreifiedOpenDecl := do
  let startingOpens ← getOpenDecls
  if startingOpens.contains o then return .alreadyOpen
  -- The namespace `open` must resolve to produce `o`. `open ns (x)` and `open ns renaming x → id`
  -- record `.explicit id ns.x`, so there must be such an `ns`.
  let ns ← match o with
    | .simple ns _ => pure ns
    | .explicit _ (.str ns _) => if ns.isAnonymous then return .inexpressible else pure ns
    | .explicit .. => return .inexpressible
  unless (← getEnv).isNamespace ns do
    return .unknownNamespace ns
  let s ← get
  -- Leaves the state as it was unless the result is `.opened`.
  let tryOpeningVia (nsCandidate : Name) : CommandElabM UnreifiedOpenDecl := do
    match ← elabOpenDeclStx (← o.toRawSyntax <|← mkIdentFromRef nsCandidate) with
    | res@(.opened newOpenArg newOpenDecls _) =>
      let isAllowed := newOpenDecls.contains o &&
        newOpenDecls.all fun d => d == o || alsoAllowed d || startingOpens.contains d
      if isAllowed then
        return res
      else
        set s; return .unexpectedOpens newOpenArg newOpenDecls
    | res => return res
  let opensSuccessfully? (nsCandidate : Name) := do
    let res ← tryOpeningVia nsCandidate
    return if res matches .opened .. then some res else none
  if let some res ← ns.findSomeSuffixM? opensSuccessfully? then return res
  -- `_root_.ns` resolves to exactly `ns`, so we report whatever happens with it.
  tryOpeningVia (rootNamespace ++ ns)
where
  /-- Elaborates -/
  elabOpenDeclStx (newOpenArg : TSyntax ``Parser.Command.openDecl) :
      CommandElabM UnreifiedOpenDecl := do
    let numStartingOpens := (← getOpenDecls).length
    let (kept, msgs) ← elabObservingMessages (← `(Parser.Command.open| open $newOpenArg))
    unless kept do return .elabFailed newOpenArg msgs
    -- `open` adds the new open declarations to the front.
    let openDecls ← getOpenDecls
    return .opened newOpenArg (openDecls.take (openDecls.length - numStartingOpens)) msgs

namespace Scope

structure UnreifiedOpenDecls where
  openCmds : Array (TSyntax ``Parser.Command.open) := #[]
  -- In the order in which they were unreified (oldest first).
  results : Array (OpenDecl × UnreifiedOpenDecl) := #[]
  unwantedPreexistingOpenDecls : List OpenDecl := []

/-- Unreify the reified `open` syntax. This is both effectful in the sense that it actually opens the scopes it successfully opens, and returns (unthrown and unlogged) errors and messages. -/
def unreifyOpenDecls (tgtOpenDecls : List OpenDecl) : CommandElabM UnreifiedOpenDecls := do
  let startingOpens ← getOpenDecls
  -- Open the oldest first. Opening one target may also open others, which are then already open.
  let results ← tgtOpenDecls.toArray.reverse.mapM fun openDecl =>
    return (openDecl, ← openDecl.unreify tgtOpenDecls.contains)
  let mut openCmds : Array (TSyntax ``Parser.Command.open) := #[]
  for (_, res) in results do
    let .opened newOpenArg _ _ := res | continue
    -- Merge consecutive plain `open`s into one `open $ids*`, which elaborates the same way. Other
    -- forms take only one namespace, so cannot be merged.
    if let `(Parser.Command.openDecl| $nss:ident*) := newOpenArg then
      if let some prev := openCmds.back? then
        if let `(Parser.Command.open| open $ids:ident*) := prev then
          openCmds := openCmds.pop.push (← `(Parser.Command.open| open $(ids ++ nss)*))
          continue
    openCmds := openCmds.push (← `(Parser.Command.open| open $newOpenArg))
  return {
    openCmds, results
    unwantedPreexistingOpenDecls := startingOpens.filter (!tgtOpenDecls.contains ·) }

-- Whether unreifying the target `OpenDecl` `o` failed.
def UnreifiedOpenDecls.failedToOpen (r : UnreifiedOpenDecls) (o : OpenDecl) : Bool :=
  r.results.any fun (o', res) => o' == o && !res.isSuccess

-- Messages about unreifying each open declaration, placed on its syntax in `opens?` if found.
def UnreifiedOpenDecls.messages (r : UnreifiedOpenDecls)
    (opens? : Option (TSyntax ``reifiedOpenStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for (o, res) in r.results do
    let ref? : Option Syntax := do o.findSyntax? (← opens?)
    match res with
    | .unknownNamespace ns =>
      msgs := msgs.push (ref?, .error, m!"Unknown namespace `{ns}`")
    | .inexpressible =>
      msgs := msgs.push (ref?, .error, m!"Cannot be written as `open` syntax")
    | .elabFailed _ elabMsgs | .opened _ _ elabMsgs =>
      for msg in elabMsgs do msgs := msgs.push (ref?, msg.severity, msg.data)
    | .unexpectedOpens newOpenArg new =>
      msgs := msgs.push (ref?, .warning, m!"`{newOpenArg}` also opens: {new}")
    | .alreadyOpen => pure ()
  return msgs

inductive UnreifiedActiveScope where
  -- `msgs` are the (non-error) messages from activating.
  | activated (id : Ident) (newScopes : NameSet) (msgs : Array Message)
  | alreadyActive
  | unknownNamespace (ns : Name)
  | elabFailed (id : Ident) (msgs : Array Message)
  -- Even `_root_.scope` did not activate exactly this scope plus allowed ones.
  | unexpectedScopes (id : Ident) (newScopes : NameSet)

-- Whether the scope is active afterwards, as intended.
def UnreifiedActiveScope.isSuccess : UnreifiedActiveScope → Bool
  | .activated .. | .alreadyActive => true
  | .unknownNamespace .. | .elabFailed .. | .unexpectedScopes .. => false

-- Activating `scope` may also activate scopes satisfying `alsoAllowed`.
def unreifyActiveScope (scope : Name) (alsoAllowed : Name → Bool := fun _ => false) :
    CommandElabM UnreifiedActiveScope := do
  if (← getActiveScopes).contains scope then return .alreadyActive
  unless (← getEnv).isNamespace scope do
    return .unknownNamespace scope
  let s ← get
  -- Leaves the state as it was unless the result is `.activated`.
  let tryActivating (scopeCandidate : Name) : CommandElabM UnreifiedActiveScope := do
    match ← elabOpenScoped (← mkIdentFromRef scopeCandidate) with
    | .activated id newScopes msgs =>
      let isAllowed := newScopes.contains scope &&
        newScopes.all fun n => n == scope || alsoAllowed n
      if isAllowed then return .activated id newScopes msgs
      else
        set s
        return .unexpectedScopes id newScopes
    | res => return res
  let activatesSuccessfully? (scopeCandidate : Name) := do
    let res ← tryActivating scopeCandidate
    return if res matches .activated .. then some res else none
  if let some res ← scope.findSomeSuffixM? activatesSuccessfully? then return res
  -- `_root_.scope` resolves to exactly `scope`, so we report whatever happens with it.
  tryActivating (rootNamespace ++ scope)
where
  elabOpenScoped (id : Ident) : CommandElabM UnreifiedActiveScope := do
    let startingScopes ← getActiveScopes
    let (kept, msgs) ← elabObservingMessages (← `(Parser.Command.open| open scoped $id:ident))
    unless kept do return .elabFailed id msgs
    return .activated id ((← getActiveScopes) \ startingScopes) msgs

structure UnreifiedActiveScopes where
  /-- A single `open scoped $id*`, if any scopes were newly opened. -/
  openScopedCmd? : Option (TSyntax ``Parser.Command.open) := none
  -- One for each target scope.
  results : Array (Name × UnreifiedActiveScope) := #[]
  unwantedPreexistingActiveScopes : NameSet := {}

-- Activates each scope in `tgtActiveScopes` which is not already active. This should come after
-- the namespace and open declarations of the target have been unreified, since these activate the
-- scopes they imply; usually only the extra ones (see `Lean.Environment.extraActiveScopes`) remain.
def unreifyActiveScopes (tgtActiveScopes : NameSet) : CommandElabM UnreifiedActiveScopes := do
  -- Activating one target may also activate others, which are then already active.
  let results ← tgtActiveScopes.toArray.mapM fun scope =>
    return (scope, ← unreifyActiveScope scope tgtActiveScopes.contains)
  let ids := results.filterMap fun
    | (_, .activated id _ _) => some id
    | _ => none
  let openScopedCmd? ← if ids.isEmpty then pure none else
    `(Parser.Command.open| open scoped $ids*)
  -- Every scope activated while unreifying is a target, so the remaining ones were already active.
  let unwantedPreexistingActiveScopes := (← getActiveScopes) \ tgtActiveScopes
  return { openScopedCmd?, results, unwantedPreexistingActiveScopes }

-- Messages about activating each scope. An implied scope's messages are placed where the target
-- (`tgtNamespace`, `tgtOpenDecls`) implies it, and an extra scope's on its syntax in `openScoped?`.
-- If an open declaration implying a scope failed, then that failure is already reported, and covers
-- failing to activate the scope too. Assumes all arguments describe the same target.
def UnreifiedActiveScopes.messages (r : UnreifiedActiveScopes) (tgtNamespace : Name)
    (tgtOpenDecls : List OpenDecl) (unreifiedOpenDecls : UnreifiedOpenDecls) (ns? : Option Ident)
    (opens? : Option (TSyntax ``reifiedOpenStx))
    (openScoped? : Option (TSyntax ``reifiedOpenScopedStx)) :
    Array (Option Syntax × MessageSeverity × MessageData) := Id.run do
  let mut msgs : Array (Option Syntax × MessageSeverity × MessageData) := #[]
  for (scope, res) in r.results do
    let (ref?, alreadyReported) : Option Syntax × Bool :=
      match activeScopeOrigin tgtNamespace tgtOpenDecls scope with
      | .extra => (do Lean.OpenDecl.findScopeSyntax? scope (← openScoped?), false)
      | .impliedByOpen o => (do o.findSyntax? (← opens?), unreifiedOpenDecls.failedToOpen o)
      | .impliedByNamespace => (ns?, false)
    match res with
    | .unknownNamespace n =>
      unless alreadyReported do
        msgs := msgs.push (ref?, .error, m!"Unknown namespace `{n}`")
    | .elabFailed _ elabMsgs =>
      unless alreadyReported do
        for msg in elabMsgs do
          msgs := msgs.push (ref?, msg.severity, msg.data)
    | .activated _ _ elabMsgs =>
      for msg in elabMsgs do
        msgs := msgs.push (ref?, msg.severity, msg.data)
    | .unexpectedScopes id new =>
      unless alreadyReported do
        msgs := msgs.push (ref?, .warning, m!"`open scoped {id}` also activates: {new.toList}")
    | .alreadyActive => pure ()
  return msgs

end Scope

end ImportGraph.Splice
