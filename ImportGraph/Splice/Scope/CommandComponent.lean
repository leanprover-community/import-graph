/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import ImportGraph.Splice.Scope.Capsule.Change

import ImportGraph.Lean.Syntax
import ImportGraph.Splice.Scope.Capsule.Syntax
import ImportGraph.Splice.Scope.UnresolveNamespace

/-!
# Command components

Lean often elaborates commands such as `open A B C` as `open A`, `open B`, `open C` behind the
scenes. This enables us to split these commands into components to better observe their effects on
the elaboration state and attribute divergences to causes, or drop failing components without
dropping everything.

`CommandComponent`s are produced from e.g. targeted `StackCapsule`s that branch off of the current
scope stack and then rendered into surface-level commands.

Note that this does not change the behavior of these commands.
-/

public section

open Lean Elab Command

namespace ImportGraph.Splice

open ImportGraph.Splice

/-- A component of a command. We split these up in order to make it easier to observe the changes
per command component and attribute divergences, and we only coalesce them into surface syntax
commands later.

E.g., instead of recording `open A B C` all at once, we process and store the command components
`open A`, `open B`, `open C`... then coalesce them to the equivalent `open A B C` only when
rendering. -/
inductive CommandComponent where
  | enter (header : ScopeHeader)
  | universe (name : Name)
  | open (ns : Ident)
  | openHiding (ns : Ident) (hidden : List Name)
  /-- `open ns (id)` -/
  | openOnly (ns : Ident) (id : Name)
  /-- `open ns renaming original → id` -/
  | openRenaming (ns : Ident) (original id : Name)
  | openScoped (ns : Ident)
  | setOption (name : Name) (value : TSyntax ``Parser.Command.optionValue)
  | variable (var : ScopeCapsule.Var)
  /-- E.g. `variable {x}`, where `var` has the new binder. -/
  | changeBinderPlicity (var : ScopeCapsule.Var)
  | include (var : ScopeCapsule.Var)
  | omit (var : ScopeCapsule.Var)
deriving Inhabited

/-- Whether we can coalesce two command components into a single command. -/
def CommandComponent.canCoalesce : CommandComponent → CommandComponent → Bool
  | .universe _, .universe _ | .open _, .open _ | .openScoped _, .openScoped _
  | .variable _, .variable _ | .changeBinderPlicity _, .changeBinderPlicity _
  | .include _, .include _ | .omit _, .omit _
  | .enter (.namespace _), .enter (.namespace _) => true
  | .openOnly ns _, .openOnly ns' _ | .openRenaming ns .., .openRenaming ns' .. =>
    ns.getId == ns'.getId
  | _, _ => false

-- The command for some components, any two of which can be joined. None if there are none, or if
-- there is no syntax for one of them (e.g. to include a variable without a name).
private def CommandComponent.renderJoined? (components : List CommandComponent) :
    Unhygienic (Option Command) := do
  let some first := components.head? | return none
  let vars := components.toArray.filterMap fun
    | .variable v | .changeBinderPlicity v => some v
    | .include v => some { v with isIncluded := true, isOmitted := false }
    | .omit v => some { v with isIncluded := false, isOmitted := true }
    | _ => none
  let opened := components.toArray.filterMap fun
    | .open ns | .openScoped ns => some ns
    | _ => none
  match first with
  | .enter (.namespace _) =>
    let name := components.foldl (init := Name.anonymous) fun
      | name, .enter (.namespace part) => .str name part
      | name, _ => name
    `(command| namespace $(mkIdent name))
  | .enter (.section name? modifiers) =>
    let name? := name?.map (mkIdent <| .mkSimple ·)
    match ← modifiers.toSyntax? with
    | some header => `(command| $header:sectionHeader section $[$name?]?)
    | none => `(command| section $[$name?]?)
  | .universe _ =>
    let names := components.toArray.filterMap fun | .universe u => some (mkIdent u) | _ => none
    `(command| universe $names*)
  | .open _ => `(command| open $opened*)
  | .openScoped _ => `(command| open scoped $opened*)
  | .openHiding ns hidden => `(command| open $ns:ident hiding $(hidden.toArray.map mkIdent)*)
  | .openOnly ns _ =>
    let ids := components.toArray.filterMap fun | .openOnly _ id => some (mkIdent id) | _ => none
    `(command| open $ns:ident ($ids*))
  | .openRenaming ns .. =>
    let (originals, ids) := Array.unzip <| components.toArray.filterMap fun
      | .openRenaming _ original id => some (mkIdent original, mkIdent id)
      | _ => none
    `(command| open $ns:ident renaming $[$originals → $ids],*)
  | .setOption name value => `(command| set_option $(mkIdent name) $(value.toAntiquotable))
  | .variable _ => return (← ScopeCapsule.Var.toVariableSyntax? vars).map (⟨·⟩)
  | .changeBinderPlicity _ => return (← ScopeCapsule.Var.toBinderChangeSyntax? vars).map (⟨·⟩)
  | .include _ => return (← ScopeCapsule.Var.toRawIncludeSyntax? vars).map (⟨·⟩)
  | .omit _ => return (← ScopeCapsule.Var.toRawOmitSyntax? vars).map (⟨·⟩)

-- The commands for `components`, in order, with adjacent ones coalesced.
def CommandComponent.render (components : List CommandComponent) : Array Command :=
  Unhygienic.run do
    (components.splitBy canCoalesce).toArray.filterMapM renderJoined?

-- The command which does only this. None if there is no syntax for it.
def CommandComponent.toCommand? (component : CommandComponent) : Option Command :=
  Unhygienic.run <| renderJoined? [component]

-- An explicit open declaration as the namespace to open, and what its name is renamed from, if it
-- is: `open ns (id)` or `open ns renaming original → id`. None if no `open` makes it.
private def explicitParts? (id declName : Name) : Option (Name × Option Name) :=
  match declName.eraseSuffix? id with
  | some .anonymous => none
  | some ns => some (ns, none)
  | none => if declName.isAtomic then none else
    some (declName.getPrefix, declName.replacePrefix declName.getPrefix .anonymous)

-- The component which makes `change` in the scope `reached`, on the way to `target`. This does not
-- say that it works: that is seen when elaborating it. None if there is no syntax for it. If
-- `mayOpenMore`, it may open more than `target` does, where this reads better.
def ScopeChange.toComponent? (env : Environment) (reached target : ScopeCapsule)
    (mayOpenMore : Bool) (change : ScopeChange) : Option CommandComponent := do
  let ctx : Scope.ResolutionContext := { reached with env }
  match change with
  | .declareUniverse u => return .universe u
  | .open (.simple ns []) =>
    return .open <| ctx.unresolveNamespace ns (mayOpenMore := mayOpenMore) fun n =>
      (target.openDecls ++ reached.openDecls).contains (.simple n [])
  | .open (.simple ns hidden) => return .openHiding (ctx.unresolveNamespaceUnique ns) hidden
  | .open (.explicit id declName) =>
    match ← explicitParts? id declName with
    -- It does not matter if this opens other namespaces, as long as they do not have an `id`.
    | (ns, none) => return .openOnly (ctx.unresolveNamespace ns fun n => !env.contains (n ++ id)) id
    | (ns, some original) => return .openRenaming (ctx.unresolveNamespaceUnique ns) original id
  | .activate ns =>
    return .openScoped <| ctx.unresolveNamespace ns (mayOpenMore := mayOpenMore) fun n =>
      target.activeScopes.contains n || reached.activeScopes.contains n
  | .setOption k v => return .setOption k (← v.toOptionValueSyntax?)
  | .declareVariable v => return .variable v
  | .changeVariable v .binder => return .changeBinderPlicity v
  | .changeVariable v .included => return .include v
  | .changeVariable v .omitted => return .omit v

end ImportGraph.Splice
