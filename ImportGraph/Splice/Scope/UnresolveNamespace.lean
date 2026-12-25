/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command

import ImportGraph.Lean.Name

/-!
# Unresolving the namespaces to `open`

`open` opens every namespace its name resolves to, which depends on the current namespace and on
what is open already. So a namespace can often be written by less than its full name, and a name can
open several of the namespaces wanted: `open Lean Nat` opens `Lean`, `Nat` and `Lean.Nat`. We ask
Lean how each name resolves (`ResolveName.resolveNamespace`).

This is to namespaces what `Lean.unresolveNameGlobal` is to declarations.
-/

public section

open Lean

namespace ImportGraph.Splice.Scope

open ImportGraph

-- What the resolution of names depends on.
structure ResolutionContext where
  env : Environment
  currNamespace : Name
  openDecls : List OpenDecl

-- Whether `open id` leaves no reading of `id` out silently, about which `linter.ambiguousOpen`
-- would warn; `resolved` is what `id` resolves to. In `namespace A`, `open B` opens only `A.B`,
-- though there may be a namespace `B` too.
private def ResolutionContext.isUnambiguous (ctx : ResolutionContext) (id : Name)
    (resolved : List Name) : Bool :=
  ctx.currNamespace.foldrPrefixes (init := true) fun outer rest =>
    let ns := outer ++ id
    rest && (!ctx.env.isNamespace ns || resolved.contains ns || ns.isPrefixOf ctx.currNamespace
      || ctx.openDecls.contains (.simple ns []))

-- How best to write the namespace `ns` in an `open`: of the names which open the fewest namespaces
-- for which not `isWanted`, the shortest. If all open some, then this is `_root_.ns`, which always
-- resolves to `ns` only, unless `mayOpenMore`: with `open Set Finset`, one does not usually mind
-- opening `Set.Finset` too.
def ResolutionContext.unresolveNamespace (ctx : ResolutionContext) (ns : Name)
    (isWanted : Name → Bool) (mayOpenMore := false) : Ident := Id.run do
  -- Then the full name reads best in Lean's error message.
  unless ctx.env.isNamespace ns do return mkIdent ns
  let mut best? : Option (Nat × Name) := none
  let mut id := Name.anonymous
  for part in ns.componentsRev do
    id := part ++ id
    let resolved := ResolveName.resolveNamespace ctx.env ctx.currNamespace ctx.openDecls id
    unless resolved.contains ns && ctx.isUnambiguous id resolved do continue
    let numUnwanted := resolved.eraseDups.countP fun n => n != ns && !isWanted n
    if best?.all (numUnwanted < ·.1) then best? := some (numUnwanted, id)
  if let some (numUnwanted, best) := best? then
    if numUnwanted == 0 || mayOpenMore then return mkIdent best
  return mkIdent (rootNamespace ++ ns)

-- The same for the kinds of `open` which take only names resolving to a single namespace.
def ResolutionContext.unresolveNamespaceUnique (ctx : ResolutionContext) (ns : Name) : Ident :=
  ctx.unresolveNamespace ns fun _ => false

end ImportGraph.Splice.Scope
