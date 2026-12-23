/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.CoreM
public import Std.Data.HashMap

open Lean

public section

namespace ImportGraph

structure Deferred (α : Type) where
  run (cancelTk : IO.CancelToken) (fileMap? : Option FileMap := none) : IO (Except MessageData α)

def Deferred.ofCoreM {α : Type} (x : CoreM α) : CoreM (Deferred α) := do
  -- This is `Core.wrapAsync`, but for the four differences marked below.
  -- Third difference: `wrapAsync` captures the current state, so clear the output collected so
  -- far for the capture, and restore it afterwards, keeping the name generators `wrapAsync`
  -- advanced.
  let saved ← get
  modify fun st => { st with
    traceState := {}, cache := {}, messages := {}, infoState := { enabled := false }
    snapshotTasks := #[] }
  let run ← Core.wrapAsync (cancelTk? := none)
      fun ((cancelTk, fileMap?) : IO.CancelToken × Option FileMap) =>
    -- First and fourth differences: the cancel token and the file map of each run.
    withReader (fun ctx => { ctx with cancelTk? := some cancelTk
                                      fileMap := fileMap?.getD ctx.fileMap }) <|
    -- Second difference: `wrapAsync` counts the heartbeats elaboration has used; start afresh.
    withCurrHeartbeats x
  modify fun st => { saved with ngen := st.ngen, auxDeclNGen := st.auxDeclNGen }
  return { run := fun cancelTk fileMap? => do
    match ← (run (cancelTk, fileMap?)).toBaseIO with
    | .ok a => return .ok a
    | .error e => return .error e.toMessageData }

structure CallCancellation where
  tokens : IO.Ref (Std.HashMap String IO.CancelToken)

namespace CallCancellation

def new : BaseIO CallCancellation := do
  return { tokens := ← IO.mkRef {} }

def token (c : CallCancellation) (id : String) : BaseIO IO.CancelToken := do
  let fresh ← IO.CancelToken.new
  c.tokens.modifyGet fun tokens => match tokens[id]? with
    | some tk => (tk, tokens)
    | none => (fresh, tokens.insert id fresh)

def cancel (c : CallCancellation) (id : String) : BaseIO Unit := do
  (← c.token id).set

def finish (c : CallCancellation) (id : String) : BaseIO Unit :=
  c.tokens.modify (·.erase id)

end CallCancellation

end ImportGraph
