/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Lean.Message
public meta import ImportGraph.Splice.Scope.Capsule.Command
public meta import ImportGraph.Splice.Scope.Capsule.Syntax
public meta import ImportGraph.Splice.Scope.Messages
public meta import ImportGraph.Splice.Scope.RunInScope
public meta import Lean.Elab.Command

/-! # Tests for elaborating a command in another scope -/

-- Elaborates the command in the scope specified (up to the default tolerance, or that named), and
-- goes back. (`reportAll` tolerates as much as the default, but reports it.) Logs the commands
-- entering the scope and restoring the stack, whether the stack was restored, and the messages.
open ImportGraph ImportGraph.Splice Scope Lean Elab Command in
elab "#test_scope "
    name?:(&"exact" <|> &"noVariables" <|> &"universeOrder" <|> &"namespaceFirst" <|> &"reportAll")?
    stx:scopeStx " in " cmd:command : command => do
  let (target, errors) ← readScopeStx ⟨stx.raw⟩
  let start ← captureStack
  let name? := name?.map (·.raw[0].getAtomVal)
  let tolerance : Tolerance := match name? with
    | some "exact" => .exact
    | some "noVariables" => { Tolerance.default with inherited.variables := false }
    | some "universeOrder" => { Tolerance.default with universeOrder := false }
    | _ => .default
  let result ← runInScope target (elabCommand cmd) tolerance
    (modifiersFirst := name? != some "namespaceFirst")
  let commands (switch : ScopeSwitch) :=
    m!"[{m!", ".joinSep (switch.commands.toList.map (m!"{·}"))}]"
  let ((), log) ← withNewMessages (keep := .nothing) do
    logSpecificationErrors ⟨stx.raw⟩ errors
    let reported := if name? == some "reportAll" then .exact else tolerance
    result.logEntering ⟨stx.raw⟩ reported
    result.logUnspecified ⟨stx.raw⟩ reported
    result.logRestoring
  let msgs := log.toArray.map fun msg => m!"\n{msg.severity}: {msg.data}"
  logInfo m!"entering: {commands result.entering}\nrestoring: {commands result.restoring}\n\
    restored: {(← captureStack) == start}\
    {if msgs.isEmpty then m!"" else m!"\nmessages:{MessageData.joinSep msgs.toList ""}"}"

-- Logs only the messages, each where it is placed in the specification.
open ImportGraph ImportGraph.Splice Scope Lean Elab Command in
elab "#test_scope_messages " stx:scopeStx : command => do
  let (target, errors) ← readScopeStx ⟨stx.raw⟩
  let result ← runInScope target (pure ())
  logSpecificationErrors ⟨stx.raw⟩ errors
  result.logEntering ⟨stx.raw⟩ .default

/-! ## Entering a scope and getting back -/

-- From inside `A`, entering `A.B` keeps `A`.
namespace A
/--
info: Nat.succ (n : Nat) : Nat
---
info: entering: [namespace B, open Nat]
restoring: [end B]
restored: true
-/
#guard_msgs in
#test_scope namespace A.B open @Nat in #check succ
end A

-- Scopes are ended down to one whose namespace is a prefix of the target's, and entered again
-- afterwards, each with its own contents, so that later `end`s behave as before.
namespace A
public meta section S
open Nat
namespace B
variable (x : Nat)
/--
info: 1 : Nat
---
info: entering: [end B, end S, namespace C]
restoring: [end C, public meta section S, open Nat, namespace B, variable (x : Nat)]
restored: true
-/
#guard_msgs in
#test_scope namespace A.C in #check 1
end B
/--
info: Nat.succ (n : Nat) : Nat
-/
#guard_msgs in
#check succ
end S
end A

-- When the target namespace is an ancestor, the section comes after the `end`s.
namespace P.Q
/--
info: entering: [end Q, section, variable (y : Nat)]
restoring: [end, namespace Q]
restored: true
-/
#guard_msgs in
#test_scope namespace P variable (y : Nat) in
theorem usesY : y = y := rfl
end P.Q

-- Namespaces entered together are ended and entered together.
namespace M.N
/--
info: 1 : Nat
---
info: entering: [end M.N, namespace Z]
restoring: [end Z, namespace M.N]
restored: true
-/
#guard_msgs in
#test_scope namespace Z in #check 1
end M.N

-- Namespaces are entered together only if nothing is done in between, but ended together anyway.
namespace M
namespace N
universe u
namespace O
/--
info: 1 : Nat
---
info: entering: [end M.N.O, namespace Z]
restoring: [end Z, namespace M.N, universe u, namespace O]
restored: true
-/
#guard_msgs in
#test_scope namespace Z in #check 1
end M.N.O

-- Section modifiers are turned on first, in a section of their own.
/--
info: x : Nat
---
info: entering: [@[expose] public section, namespace C, variable (x : Nat)]
restoring: [end C, end]
restored: true
-/
#guard_msgs in
#test_scope @[expose] public section namespace C variable (x : Nat) in #check x

/-! ## When to enter a section, and when to end one -/

-- What is added without entering a scope goes in a new section, so that restoring the stack can end
-- it instead of a scope which was there before.
namespace Foo
/--
info: entering: [section, variable (n : Nat)]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope namespace Foo variable (n : Nat) in theorem usesVariable : n = n := rfl
/--
info: Foo.usesVariable (n : Nat) : n = n
-/
#guard_msgs in
#check usesVariable
end Foo

-- The same for including a variable, which cannot be undone.
section
variable (z : Nat)
/--
info: entering: [section, include z]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope variable (z : Nat) include 0 in theorem usesZ : z = z := rfl
end

-- If nothing is added, there is no need for a section.
section
open Nat
/--
info: Nat.succ (n : Nat) : Nat
---
info: entering: []
restoring: []
restored: true
-/
#guard_msgs in
#test_scope open @Nat in #check succ
end

-- Nor is there if what is to be added is not known. But whether a variable can be declared is only
-- seen in the scope, so then there is.
section
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
error: Unknown namespace `DoesNotExist`
-/
#guard_msgs in
#test_scope open @DoesNotExist in #check 1
/--
info: 1 : Nat
---
info: entering: [section]
restoring: [end]
restored: true
messages:
error: Unknown namespace `DoesNotExist`
error: Unknown identifier `Does.Not.Exist`
-/
#guard_msgs in
#test_scope open @DoesNotExist variable (x : Does.Not.Exist) in #check 1
end

-- What the command adds to a scope we entered goes when that is ended.
namespace A
/--
info: entering: [namespace B]
restoring: [end B]
restored: true
-/
#guard_msgs in
#test_scope namespace A.B in open Nat
end A

-- We assume that the command does not modify the scopes otherwise. If an `end` is not possible
-- then, it is left out.
/--
info: entering: [namespace New]
restoring: []
restored: false
messages:
warning: [DRAFT] `end New` is left out, as it is not possible: the innermost scope is `section`
-/
#guard_msgs in
#test_scope namespace New in section
end
end New

-- A surplus `open` is tolerated by default, but not exactly: then the section is ended, and
-- entered again afterwards.
section
open Nat
/--
info: Nat.succ (n : Nat) : Nat
---
info: entering: []
restoring: []
restored: true
messages:
information: The entered scope has the following unintended parts:
  open Nat
-/
#guard_msgs in
#test_scope in #check succ
/--
info: 1 : Nat
---
info: entering: [end]
restoring: [section, open Nat]
restored: true
-/
#guard_msgs in
#test_scope exact in #check 1
end

-- Any part can be tolerated or not: here the `open` stays, and only the inner section is ended.
section
open Nat
section
variable (n : Nat)
/--
info: Nat.succ (n : Nat) : Nat
---
info: entering: [end]
restoring: [section, variable (n : Nat)]
restored: true
messages:
information: The entered scope has the following unintended parts:
  open Nat
-/
#guard_msgs in
#test_scope noVariables in #check succ
end
end

-- Section modifiers can only be removed by ending the section which has them, with all inside it.
public section
namespace Modified
/--
info: 1 : Nat
---
info: entering: [end Modified, end, namespace Modified]
restoring: [end Modified, public section, namespace Modified]
restored: true
-/
#guard_msgs in
#test_scope namespace Modified in #check 1
end Modified
end

-- Even if not all can be reached, as much as possible is: the section is ended for its modifier.
public section
/--
info: entering: [end]
restoring: [public section]
restored: true
messages:
error: Unknown namespace `DoesNotExist`
-/
#guard_msgs in
#test_scope open @DoesNotExist in def d := 1
end

/-! ## What was added again is restored too -/

-- The inner `x` shadows the outer one, though it looks the same.
section
variable (x : Nat)
namespace A
variable (x : Nat) (h : x = 1)
open Nat
section
open Nat
/--
info: 1 : Nat
---
info: entering: [end, end A, namespace B]
restoring: [end B, namespace A, open Nat, variable (x : Nat) (h : x = 1), section, open Nat]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (x : Nat)
-/
#guard_msgs in
#test_scope namespace B in #check 1
end
end A
end

/-! ## Unresolving the namespaces to `open` -/

-- One name can open several of the namespaces wanted.
/--
info: 1 : Nat
---
info: entering: [section, open Lean Nat]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope open @Lean @Nat @Lean.Nat in #check 1

-- In whatever order they are.
/--
info: 1 : Nat
---
info: entering: [section, open Lean Nat, open Std (HashMap)]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope open @Lean @Nat (HashMap → @Std.HashMap) @Lean.Nat in #check 1

-- `open Lean Nat` opens `Lean.Nat` too, which is not wanted. But as more `open`s are tolerated, this
-- is no reason to write `_root_.Nat`.
/--
info: 1 : Nat
---
info: entering: [section, open Lean Nat]
restoring: [end]
restored: true
messages:
information: `open Lean Nat` also opens: [Lean.Nat]
-/
#guard_msgs in
#test_scope open @Lean @Nat in #check 1

-- What our own commands add is told apart from what was there.
section
open Std
/--
info: 1 : Nat
---
info: entering: [section, open Lean Nat]
restoring: [end]
restored: true
messages:
warning: `open Lean Nat` also opens: [Lean.Nat]
warning: The entered scope has the following unintended parts:
  open Std
-/
#guard_msgs in
#test_scope reportAll open @Lean @Nat in #check 1
end

-- Each name is as short as possible on its own, and each form of `open` is written once.
/--
info: (HashMap,
  HashSet) : ((α : Type u_2) → Type u_1 → [BEq α] → [Hashable α] → Type (max u_2 u_1)) ×
  ((α : Type u_3) → [BEq α] → [Hashable α] → Type u_3)
---
info: entering: [section, open
  Lean, open _root_.Nat hiding
  add, open Elab.Tactic Meta.Simp, open Std (HashMap HashSet), open _root_.Std renaming HashMap → HM, HashSet → HS]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope
  open @Lean (@Nat hiding add) @Lean.Elab.Tactic @Lean.Meta.Simp (HashMap → @Std.HashMap)
    (HashSet → @Std.HashSet) (HM → @Std.HashMap) (HS → @Std.HashSet)
in #check (HM, HashSet)

-- `open scoped` too.
/--
info: 1 : Nat
---
info: entering: [section, open Lean, open scoped Elab.Tactic Std]
restoring: [end]
restored: true
messages:
information: `open scoped Elab.Tactic Std` also activates: [Lean.Std]
-/
#guard_msgs in
#test_scope open @Lean open scoped @Lean.Elab.Tactic @Std in #check 1

-- In `X`, `open Nat` opens `X.Nat` only.
namespace X.Nat end X.Nat
namespace X
/--
info: Nat.succ (n : Nat) : Nat
---
info: entering: [section, open _root_.Nat]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope namespace X open @Nat in #check succ
-- Lean would warn that `open Nat` is ambiguous here if it were written in the source.
/--
info: 1 : Nat
---
info: entering: [section, open X.Nat]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope namespace X open @X.Nat in #check 1
end X

-- Entering a namespace creates it, so it can be opened then.
/--
info: 1 : Nat
---
info: entering: [namespace New, open New]
restoring: [end New]
restored: true
-/
#guard_msgs in
#test_scope namespace New open @New in #check 1

/-! ## Variables -/

-- One which cannot be added does not keep the others from being added together.
/--
info: entering: [namespace Foo.Bar, variable (a b : Nat) {α : Type} [Inhabited α] (z : α) (h : a = b), include h]
restoring: [end Foo.Bar]
restored: true
messages:
error: Unknown identifier `Does.Not.Exist`
-/
#guard_msgs in
#test_scope namespace Foo.Bar
  variable (x : Does.Not.Exist) (a b : Nat) {α : Type} [Inhabited α] (z : α) (h : a = b) include 6
in example : True := by have := h; trivial

/-! ## Changing the binders of variables -/

-- `variable {x}` changes a variable of an enclosing scope. This is restored too, by one command.
section
variable (x y : Nat) {α : Type} [inst : Inhabited α]
namespace A
variable {x y} (α inst)
/--
info: 1 : Nat
---
info: entering: [end A, namespace B]
restoring: [end B, namespace A, variable {x y} (α inst)]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (x : Nat)
  variable (y : Nat)
  variable {α : Type}
  variable [inst : Inhabited α]
-/
#guard_msgs in
#test_scope namespace B in #check 1

-- On the way in, the variables there are are changed, in a new section, instead of shadowed.
/--
info: entering: [section, variable (x), variable (n : Nat)]
restoring: [end]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (α : Type)
  variable (inst : Inhabited α)
-/
#guard_msgs in
#test_scope namespace A variable (x : Nat) {y : Nat} (n : Nat) in
theorem changed : (x, y) = (x, y) := rfl
/--
info: A.changed (x : Nat) {y : Nat} : (x, y) = (x, y)
-/
#guard_msgs in
#check changed

-- A variable which is shadowed cannot be changed, but it could be before it was shadowed.
variable (x : Bool)
/--
info: 1 : Nat
---
info: entering: [end A, namespace B]
restoring: [end B, namespace A, variable {x y} (α inst), variable (x : Bool)]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (x : Nat)
  variable (y : Nat)
  variable {α : Type}
  variable [inst : Inhabited α]
-/
#guard_msgs in
#test_scope namespace B in #check 1
/--
info: entering: [end A, namespace A]
restoring: [end A, namespace A, variable {x y} (α inst), variable (x : Bool)]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (y : Nat)
  variable {α : Type}
  variable [inst : Inhabited α]
-/
#guard_msgs in
#test_scope namespace A variable (x : Nat) in theorem shadowed : x = x := rfl
end A
end

-- Of variables with the same name, `variable` changes the last one, and `include` the first.
section
variable {x : Nat} (x : Nat)
namespace A
variable ⦃x⦄
include x
/--
info: 1 : Nat
---
info: entering: [end A, namespace B]
restoring: [end B, namespace A, variable ⦃x⦄, include x]
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable {x : Nat}
  variable (x : Nat)
-/
#guard_msgs in
#test_scope namespace B in #check 1
end A
end

/-! ## The order of universes and variables -/

-- Universe parameters are in the order in which the universes were declared. By default, another
-- order is no reason to end a scope, but there is a note.
section
universe v
/--
info: 1 : Nat
---
info: entering: [namespace A, universe u]
restoring: [end A]
restored: true
messages:
information: [DRAFT] The universes are in the order `v u`, not `u v`. This matters only where they are given explicitly.
-/
#guard_msgs in
#test_scope universe u v namespace A in #check 1
-- If this is not tolerated, the scope is ended.
/--
info: entering: [end, namespace A, universe u v]
restoring: [end A, section, universe v]
restored: true
-/
#guard_msgs in
#test_scope universeOrder universe u v namespace A in
def pair (α : Type u) (β : Type v) := α × β
set_option pp.universes true in
/--
info: A.pair.{u, v} (α : Type u) (β : Type v) : Type (max u v)
-/
#guard_msgs in
#check A.pair
-- Those which are there can come first, and others do not matter.
/--
info: 1 : Nat
---
info: entering: [section, universe w]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope universe v w in #check 1
end

-- Likewise for variables, which become arguments in order.
section
variable (y : Nat)
/--
info: entering: [end, section, variable (x y : Nat)]
restoring: [end, section, variable (y : Nat)]
restored: true
-/
#guard_msgs in
#test_scope variable (x : Nat) (y : Nat) in theorem ordered (h : x < y) : x ≤ y := Nat.le_of_lt h
/--
info: ordered (x y : Nat) (h : x < y) : x ≤ y
-/
#guard_msgs in
#check ordered
/--
info: 1 : Nat
---
info: entering: [section, variable (z : Nat)]
restoring: [end]
restored: true
-/
#guard_msgs in
#test_scope variable (y : Nat) (z : Nat) in #check 1
end

-- A name refers to the last variable of that name, which must be the one asked for.
section
variable (x : Nat) (x : Int)
/--
info: x : Nat
---
info: entering: [end, section, variable (x : Nat)]
restoring: [end, section, variable (x : Nat) (x : Int)]
restored: true
-/
#guard_msgs in
#test_scope variable (x : Nat) in #check x
/--
info: x : Int
---
info: entering: []
restoring: []
restored: true
messages:
information: The entered scope has the following unintended parts:
  variable (x : Nat)
-/
#guard_msgs in
#test_scope variable (x : Int) in #check x
end

-- The variable `x` which `h` is about is not the last one.
section
variable (x : Nat) (h : x = 0) (x : Nat)
/--
info: entering: [end, section, variable (x : Nat) (h : x = 0)]
restoring: [end, section, variable (x : Nat) (h : x = 0) (x : Nat)]
restored: true
-/
#guard_msgs in
#test_scope variable (x : Nat) (h : x = 0) in example : x = 0 := by exact h
end

/-! ## Messages -/

-- What cannot be added is reported once, and does not keep the rest from being added. What does
-- not exist need not be hidden.
/--
info: 1 : Nat
---
info: entering: [section, universe u, open Nat Lean, open scoped Std, set_option pp.proofs true]
restoring: [end]
restored: true
messages:
error: a universe level named `u` has already been declared
error: Unknown namespace `DoesNotExist`
error: Unknown constant `Nat.foo`
error: Unknown namespace `NorThis`
error: Unknown option `not.an.option`
information: `open scoped Std` also activates: [Lean.Std]
-/
#guard_msgs in
#test_scope universe u u open @DoesNotExist (@Nat hiding foo) @Lean
  open scoped @NorThis @Std set_options pp.proofs true, not.an.option true in #check 1

-- Warnings do not keep anything from being added.
/--
info: 1 : Nat
---
info: entering: [section, open List (beq_cons₂)]
restoring: [end]
restored: true
messages:
warning: `List.beq_cons₂` has been deprecated: Use `List.beq_cons_cons` instead
-/
#guard_msgs in
#test_scope open (beq_cons₂ → @List.beq_cons₂) in #check 1

-- The command creates what could not be opened before it, which makes no difference.
/--
info: entering: []
restoring: []
restored: true
messages:
error: Unknown namespace `Later`
-/
#guard_msgs in
#test_scope open @Later in def Later.x := 1

-- What no syntax makes is reported too: `open` cannot open what is not in a namespace.
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
error: Unknown constant `atRoot`
-/
#guard_msgs in
#test_scope open (x → @atRoot) in #check 1

-- Nor is there syntax for an option with a name as its value.
namespace WithName
run_cmd Lean.Elab.Command.modifyScope fun scope =>
  { scope with opts := scope.opts.set `pp.proofs `some.name }
/--
info: 1 : Nat
---
info: entering: [end WithName, namespace Other]
restoring: [end Other, namespace WithName]
restored: false
messages:
error: There is no valid way to write `set_option pp.proofs `some.name` in source code.

Note: [DRAFT] This is from restoring `namespace WithName`
-/
#guard_msgs in
#test_scope namespace Other in #check 1
end WithName

-- A command which does more than it is for is kept, and what else it did is reported. One which does
-- not get us closer is not kept.
section
open Lean Elab Command in
local elab_rules : command
  | `(universe $u:ident) => match u.getId with
    | `more => modifyScope fun scope => { scope with
        levelNames := `more :: scope.levelNames, opts := scope.opts.set `pp.proofs true }
    | `nothing => pure ()
    | `another => modifyScope fun scope => { scope with levelNames := `other :: scope.levelNames }
    | _ => throwUnsupportedSyntax
/--
info: 1 : Nat
---
info: entering: [section, universe more]
restoring: [end]
restored: true
messages:
warning: `universe more` also does
  set_option pp.proofs true
error: [DRAFT] Could not get
  universe nothing
as `universe nothing` does nothing
error: [DRAFT] Could not get
  universe another
as `universe another` does
  universe other
-/
#guard_msgs in
#test_scope universe more nothing another in #check 1
end

-- Messages are placed on what they concern.
/--
@ +2:13...14
error: a universe level named `u` has already been declared
---
@ +3:13...25
error: Unknown namespace `DoesNotExist`
---
@ +4:15...22
error: Unknown namespace `NorThis`
---
@ +5:14...27
error: Unknown option `not.an.option`
---
@ +6:30...44
error: Unknown identifier `Does.Not.Exist`
---
@ +6:30...44
error: Unknown identifier `Does.Not.Exist`
---
@ +6:47...55
error: Unknown identifier `Nor.This`
-/
#guard_msgs (positions := true) in
#test_scope_messages
  universe u u
  open @Nat @DoesNotExist
  open scoped @NorThis
  set_options not.an.option true
  variable (a b : Nat) (x y : Does.Not.Exist) [Nor.This]

-- What a command also does is reported on the identifier responsible, though the message quotes the
-- whole command. So is what is wrong within a single `open`.
/--
@ +2:36...40
error: Unknown constant `List.nope`
---
@ +2:50...58
error: Unknown constant `Nat.nope`
---
@ +2:14...17
info: `open Lean Nat` also opens: [Lean.Nat]
---
@ +3:33...36
info: `open scoped Elab.Tactic Std` also activates: [Lean.Std]
-/
#guard_msgs (positions := true) in
#test_scope_messages
  open @Lean @Nat (@List hiding map nope) (foo → @Nat.nope)
  open scoped @Lean.Elab.Tactic @Std

-- What comes before what it depends on is tried again after that, and the order is reported.
section
set_option autoImplicit false
/--
info: entering: [section, variable (x : Nat) (h : x = 0), include h]
restoring: [end]
restored: true
messages:
warning: [DRAFT] The variables are
  variable (x : Nat)
  variable (h : x = 0)
instead of
  variable (h : x = 0)
  variable (x : Nat)
information: The entered scope has the following unintended parts:
  set_option autoImplicit false
-/
#guard_msgs in
#test_scope variable (h : x = 0) (x : Nat) include 0 in example : x = 0 := h
end

/-! ## Scopes modified by metaprograms -/

-- A scope need not extend the one it was entered from. Then it cannot be entered again as it was.
section
open Nat
namespace A
open Lean
run_cmd Lean.Elab.Command.modifyScope fun scope =>
  { scope with openDecls := scope.openDecls.take 1 }
/--
info: 1 : Nat
---
info: entering: [end A, namespace B]
restoring: [end B, namespace A, open Lean]
restored: false
messages:
information: The entered scope has the following unintended parts:
  open Nat
warning: The scope stack is restored but for the following, which cannot be removed by ending scopes:
  open Nat

Note: [DRAFT] This is from restoring `namespace A`
-/
#guard_msgs in
#test_scope namespace B in #check 1
end A
end

/-! ## What cannot be avoided -/

-- What was declared at the top level of the file cannot be removed, so the order cannot be changed.
universe v
variable (y : Nat)
/--
info: 1 : Nat
---
info: entering: [section, universe u, variable (x : Nat)]
restoring: [end]
restored: true
messages:
information: [DRAFT] The universes are in the order `v u`, not `u v`. This matters only where they are given explicitly.
warning: [DRAFT] The variables are
  variable (y : Nat)
  variable (x : Nat)
instead of
  variable (x : Nat)
  variable (y : Nat)
-/
#guard_msgs in
#test_scope universe u v variable (x : Nat) (y : Nat) in #check 1

-- Nor is it a reason to end any scope.
section
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
warning: The entered scope has the following unintended parts:
  variable (y : Nat)
-/
#guard_msgs in
#test_scope exact universe v in #check 1
end

-- Nor can what shadows a variable be removed.
variable (y : Bool)
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
warning: [DRAFT] The name of
  variable (y : Nat)
refers to another variable instead, declared later:
  variable (y : Bool)
information: The entered scope has the following unintended parts:
  universe v
  variable (y : Bool)
-/
#guard_msgs in
#test_scope variable (y : Nat) in #check 1

/-! ## Section modifiers and namespaces -/

-- The namespace can be entered first instead.
/--
info: 1 : Nat
---
info: entering: [namespace B, @[expose] public section, universe w]
restoring: [end, end B]
restored: true
messages:
information: The entered scope has the following unintended parts:
  universe v
  variable (y : Nat)
  variable (y : Bool)
-/
#guard_msgs in
#test_scope namespaceFirst @[expose] public section universe w namespace B in #check 1

/-! ## What the names of variables refer to -/

variable (a : Nat) (a : Int) (b : Nat) (a : Bool)

-- What shadows a variable in the target counts even if it could not be declared.
/--
info: 1 : Nat
---
info: entering: [section]
restoring: [end]
restored: true
messages:
error: Unknown identifier `Does.Not.Exist`
information: The entered scope has the following unintended parts:
  universe v
  variable (y : Nat)
  variable (y : Bool)
  variable (a : Int)
  variable (a : Bool)
-/
#guard_msgs in
#test_scope variable (a : Nat) (a : Does.Not.Exist) (b : Nat) in #check 1

-- Only the last `a` targeted should be what `a` refers to, in whatever order they are.
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
warning: [DRAFT] The variables are
  variable (y : Nat)
  variable (y : Bool)
  variable (a : Nat)
  variable (a : Int)
  variable (b : Nat)
  variable (a : Bool)
instead of
  variable (a : Int)
  variable (a : Nat)
warning: [DRAFT] The name of
  variable (a : Nat)
refers to another variable instead, declared later:
  variable (a : Bool)
information: The entered scope has the following unintended parts:
  universe v
  variable (y : Nat)
  variable (y : Bool)
  variable (b : Nat)
  variable (a : Bool)
-/
#guard_msgs in
#test_scope variable (a : Int) (a : Nat) in #check 1

-- If what `a` refers to is targeted too, then they are just not in order.
/--
info: 1 : Nat
---
info: entering: []
restoring: []
restored: true
messages:
warning: [DRAFT] The variables are
  variable (y : Nat)
  variable (y : Bool)
  variable (a : Nat)
  variable (a : Int)
  variable (b : Nat)
  variable (a : Bool)
instead of
  variable (a : Bool)
  variable (a : Nat)
information: The entered scope has the following unintended parts:
  universe v
  variable (y : Nat)
  variable (y : Bool)
  variable (a : Int)
  variable (b : Nat)
-/
#guard_msgs in
#test_scope variable (a : Bool) (a : Nat) in #check 1
