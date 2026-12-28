/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Basic.Var
public import Lean.Elab.Command.Scope
meta import Lean.Parser.Term

namespace ImportGraph.Splice

open Lean Elab Command

public section

namespace ScopeCapsule.Var

open Parser.Term in
/-- Expands a bracketed binder into one `Vars` per variable it introduces, in the same order as
`Lean.Elab.Command.getBracketedBinderIds`. The resulting `Vars` have their `isIncluded` and
`isOmitted` fields set to `false` by default. -/
def ofBracketedBinder (srcDecl : TSyntax ``bracketedBinder) : Array Var :=
  match srcDecl with
  | `(bracketedBinderF|($ids* $[: $ty?]? $[$annotation?]?)) =>
    mapIdents .default ids ty? annotation?
  | `(bracketedBinderF|{$ids* $[: $ty?]?}) => mapIdents .implicit ids ty? none
  | `(bracketedBinderF|⦃$ids* $[: $ty?]?⦄) => mapIdents .strictImplicit ids ty? none
  | `(bracketedBinderF|[$id : $ty]) =>
    #[{ srcDecl, numVars := 1, id? := some (0, id), type? := ty, binderInfo := .instImplicit }]
  | `(bracketedBinderF|[$ty]) =>
    #[{ srcDecl, numVars := 1, id? := none, type? := ty, binderInfo := .instImplicit }]
  | _ => #[]
where
  mapIdents (binderInfo : BinderInfo) (ids : TSyntaxArray [`ident, `Lean.Parser.Term.hole])
      (type?) (annotation?) : Array Var :=
    let numVars := ids.size
    ids.mapIdx fun idx id =>
      { srcDecl, numVars, id? := some (idx, id), type?, annotation?, binderInfo }

end ScopeCapsule.Var

/-- Expands the `variable`s of `scope` into one `Vars` per variable, recording whether each is
`include`d or `omit`ted. Entries are in `varUIds` order (which is inherited from expanding
`varDecls`). Assumes the `Scope` is well-formed, i.e. that `varUIds` is the right size. -/
def Lean.Elab.Command.Scope.toVars (scope : Scope) : Array ScopeCapsule.Var := Id.run do
  let vars := scope.varDecls.flatMap ScopeCapsule.Var.ofBracketedBinder
  return vars.zipWith (bs := scope.varUIds) fun var uid =>
    { var with
      isIncluded := scope.includedVars.contains uid
      isOmitted := scope.omittedVars.contains uid }
