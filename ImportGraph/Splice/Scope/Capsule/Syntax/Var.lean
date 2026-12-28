/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Basic.Var

import ImportGraph.Splice.Scope.Capsule.Capture.Var
import ImportGraph.Splice.Scope.Capsule.Parser
import ImportGraph.Lean.Syntax

open Lean Parser Elab Command

public section

namespace ImportGraph.Splice.ScopeCapsule.Var

open ImportGraph.Splice Scope ScopeCapsule

open Parser Term in
/-- Modify the binder idents in `bracketedBinder`s which are **not** instance-implicit binders.
Returns `none` if `binder` is an instance-implicit binder.

(Instance implicit binders can only have no identifiers or one identifier, and so don't fit
the type signature well.) -/
@[inline] def modifyBinderIdents? (binder : TSyntax ``Parser.Term.bracketedBinder)
    -- We don't use `binderIdent` since it's not created in antiquotations.
    (f : TSyntaxArray [`ident, ``hole] → TSyntaxArray [`ident, ``hole])
    : Option (TSyntax ``Parser.Term.bracketedBinder) :=
  match binder.raw.getKind with
  | ``explicitBinder | ``implicitBinder | ``strictImplicitBinder =>
    -- In all three, argument 1 is the `many1 binderIdent` node.
    some ⟨binder.raw.modifyArg 1 (·.modifyArgs (f <| ·.map TSyntax.mk))⟩
  | _ => none

open Parser Term in
/-- Adds a binder ident to the idents in the given bracketed binder. Does not handle
instance-implicit binders whatsoever, and returns `none` if `binder` is instance-implicit. -/
@[inline] def pushBinderIdent? (binder : TSyntax ``Parser.Term.bracketedBinder)
    (id : TSyntax [`ident, ``hole])
    : Option (TSyntax ``Parser.Term.bracketedBinder) :=
  modifyBinderIdents? binder (·.push id)

open Parser.Term in
/-- If a variable can be coalesced into the given binder, coalesce it, otherwise return `none`.
Note that this does not ensure that shadowing is avoided. -/
@[inline] def coalesce? (binder : TSyntax ``bracketedBinder) (v : Var)
    : Option (TSyntax ``bracketedBinder) := do
  match binder with
  | `(bracketedBinderF|($_* $[: $ty?]? $[$annotation?]?)) =>
    guard <| v.binderInfo.isExplicit && ty? == v.type? && annotation? == v.annotation?
    let (_, id) ← v.id?
    pushBinderIdent? binder id
  | `(bracketedBinderF|{$_* $[: $ty?]?}) =>
    guard <| v.binderInfo.isImplicit && ty? == v.type?
    let (_, id) ← v.id?
    pushBinderIdent? binder id
  | `(bracketedBinderF|⦃$_* $[: $ty?]?⦄) =>
    guard <| v.binderInfo.isStrictImplicit && ty? == v.type?
    let (_, id) ← v.id?
    pushBinderIdent? binder id
  | _ => none

/-- Whether `v.srcDecl` is correct as surface syntax for `v`. (E.g., the binder info may
have been updated since.) -/
def isSrcDecl (v : Var) : Bool :=
  v.numVars = 1 && (ofBracketedBinder v.srcDecl).any (·.intrinsicEq v)

/-- Puts the variable in a single binder. (Note that the `v.srcDecl` may contain multiple
variables, so this is nontrivial. Uses the `srcDecl` if possible; see `Var.isSrcDecl`.)
Returns `none` if the syntax is malformed. -/
def toBinder? [Monad m] [MonadQuotation m] (v : Var)
    : m (Option (TSyntax ``Parser.Term.bracketedBinder)) := do
  if v.isSrcDecl then return v.srcDecl else
  match v.binderInfo with
  | .default =>
    let some (_, id) := v.id? | return none
    -- For some reason, Lean complains about an already-used pattern variable
    -- if `$[$v.annotation]?` is used. Presumably this is a bug.
    if let some annotation := v.annotation? then
      `(Parser.Term.bracketedBinderF|($id $[: $v.type?]? $annotation))
    else `(Parser.Term.bracketedBinderF|($id $[: $v.type?]?))
  | .implicit =>
    let some (_, id) := v.id? | return none
    `(Parser.Term.bracketedBinderF|{$id $[: $v.type?]?})
  | .strictImplicit =>
    let some (_, id) := v.id? | return none
    `(Parser.Term.bracketedBinderF|⦃$id $[: $v.type?]?⦄)
  | .instImplicit =>
    let some type := v.type? | return none
    if v.id?.isNone then `(Parser.Term.bracketedBinderF|[$type]) else
    let some id := v.ident? | return none
    `(Parser.Term.bracketedBinderF|[$id:ident : $type])

-- Note that this cannot (in general) be made more efficient by relying on `numVars`, as the
-- variables may have been modified.
/-- Collects the binders from `vars`, deduplicating as appropriate. Does not assume anything about the validity of `numVars` or the presence of other variables from the same `srcDecl` in `vars`.
Returns `none` (only) if the syntax is malformed; may return an empty array. -/
def toBinders (vars : Array Var) [Monad m] [MonadQuotation m]
    : m (Option <| Array (TSyntax ``Parser.Term.bracketedBinder)) := do
  let mut varDecls : Array (TSyntax ``Parser.Term.bracketedBinder) := #[]
  for var in vars do
    -- Try to coalesce
    if let some mostRecentBinder := varDecls.back? then
      if let some coalesced := var.coalesce? mostRecentBinder then
        varDecls := varDecls.pop.push coalesced
        continue
    -- else, just push a new binder
    if let some binder ← var.toBinder? then
      varDecls := varDecls.push binder
    else return none -- Syntax is malformed.
  return varDecls

/-- Reifies the binders of `vars` into `variable ...` syntax if there are any, else returns `none`.
Removes any trailing whitespace from variables. Note that this may also be used for binder plicity
update commands like `variable {x}` by stripping the type and annotation. -/
def toVariableSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``Parser.Command.variable)) := do
  if vars.isEmpty then
    return none
  let some binders ← toBinders vars | return none
  let binders := binders.map (·.unsetTrailing)
  `(Parser.Command.variable| variable $binders*)

/-- A `variable` binder plicity update command, e.g. `variable {x y}`. None if there are no `vars`,
or any of them do not have binder identifiers. -/
def toBinderUpdateSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``Parser.Command.variable)) := do
  let untyped? := vars.mapM fun v => do
    let id ← v.ident?
    let v := { v with type? := none, annotation? := none }
    -- Note: `(i : Inhabited Nat)` may be updated with `variable [i]`, as though `i` is the type.
    return if v.binderInfo.isInstImplicit then { v with id? := none, type? := some ⟨id⟩ } else v
  let some untyped := untyped? | return none
  toVariableSyntax? untyped

/-- The indices of the variables for which `p` holds, as syntax. This is used to produce the
`include i j k` reified syntax. -/
private def indicesWhere {m} [Monad m] [MonadQuotation m] (vars : Array Var) (p : Var → Bool) :
    m (Array NumLit) := do
  let mut idxs := #[]
  for h : i in 0...vars.size do
    if p vars[i] then
      idxs := idxs.push <| Syntax.mkNatLit i (.fromRef (← getRef))
  return idxs

/-- Reifies the `include`d variables among `vars` into `include ...` syntax if there are any. -/
def toIncludeSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``reifiedIncludeStx)) := do
  let idxs ← indicesWhere vars (·.isIncluded)
  if idxs.isEmpty then return none
  `(reifiedIncludeStx| include $idxs*)

/-- Reifies the `omit`ted variables among `vars` into `omit ...` syntax if there are any. -/
def toOmitSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``reifiedOmitStx)) := do
  let idxs ← indicesWhere vars (·.isOmitted)
  if idxs.isEmpty then return none
  `(reifiedOmitStx| omit $idxs*)

/--
Reifies `vars` into `variable ...` syntax, followed by `include ...` and `omit ...` as needed.
-/
def toSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``reifiedVariableStx)) := do
  let some variableStx ← toVariableSyntax? vars | return none
  `(reifiedVariableStx| $variableStx $(← toIncludeSyntax? vars)? $(← toOmitSyntax? vars)?)

/-- Read an `Array Var` from reified variable syntax. -/
def ofSyntax? : TSyntax ``reifiedVariableStx → Option (Array Var)
  | `(reifiedVariableStx| variable $varDecls* $[include $includeIdxs*]? $[omit $omitIdxs*]?) => do
    let mut vars := #[]
    for varDecl in varDecls do
      let new := Var.ofBracketedBinder varDecl
      if new.isEmpty then none
      vars := vars ++ new
    if let some includeIdxs := includeIdxs then
      for idx in includeIdxs do
        unless idx.getNat < vars.size do none
        vars := vars.modify idx.getNat ({ · with isIncluded := true })
    if let some omitIdxs := omitIdxs then
      for idx in omitIdxs do
        unless idx.getNat < vars.size do none
        vars := vars.modify idx.getNat ({ · with isOmitted := true })
    return vars
  | _ => none

-- TODO: move?

/-- Produces surface `include` syntax from any `Var`s that have `isIncluded := true`. -/
def toRawIncludeSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``Parser.Command.include)) := do
  let ids := vars.filterMap fun var => do
    guard var.isIncluded
    -- Ignore holes, just in case, since these cannot be `include`d
    return (← var.ident?).unsetTrailing
  if ids.isEmpty then return none
  `(Parser.Command.include| include $ids*)

/-- Produces surface `omit` syntax from any `Var`s that have `isOmitted := true`. -/
def toRawOmitSyntax? {m} [Monad m] [MonadQuotation m] (vars : Array Var) :
    m (Option (TSyntax ``Parser.Command.omit)) := do
  let mut omittedBinder : TSyntaxArray [`ident, ``Parser.Term.instBinder] := #[]
  for var in vars do
    unless var.isOmitted do continue
    if var.binderInfo matches .instImplicit then
      if let `(Parser.Term.instBinder|$binder:instBinder) := var.srcDecl then
        omittedBinder := omittedBinder.push binder
    else if let some id := var.ident? then
      omittedBinder := omittedBinder.push id
  if omittedBinder.isEmpty then return none
  `(Parser.Command.omit| omit $omittedBinder*)
