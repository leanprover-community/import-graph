/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.CoreM

/-!
# Utilities for deferring a computation to a widget
-/

open Lean

public section

namespace ImportGraph

/-- A computation in `IO` to be run later, possibly multiple times, which takes in an
`IO.CancelToken` and, optionally, a `FileMap`. -/
structure Deferred (α : Type) where
  run (cancelTk : IO.CancelToken) (fileMap? : Option FileMap := none) : IO (Except MessageData α)

/-- Like `Core.wrapAsync`, captures `x` to be run later in the current `CoreM` state and context.
When running later, the ambient `FileMap` may be replaced relative to the current one. Note that
the `CoreM` state is not persisted out of `x`. -/
def Deferred.ofCoreM {α : Type} (x : CoreM α) : CoreM (Deferred α) := do
  -- This is `Core.wrapAsync`, adapted to run later, and perhaps more than once.
  -- `wrapAsync` captures the current state. `x` has no use for the snapshot tasks, so don't keep
  -- them alive.
  let { snapshotTasks, .. } ← get
  modify ({ · with snapshotTasks := #[] })
  let run ← Core.wrapAsync (cancelTk? := none)
      fun ((cancelTk, fileMap?) : IO.CancelToken × Option FileMap) =>
    -- Each run has its own cancel token, and may be given the file's current text.
    withReader (fun ctx => { ctx with
      cancelTk? := some cancelTk
      fileMap := fileMap?.getD ctx.fileMap }) <|
    -- `wrapAsync` counts the heartbeats elaboration has used; start afresh.
    withCurrHeartbeats x
  modify ({ · with snapshotTasks })
  return { run := fun cancelTk fileMap? => do
    match ← (run (cancelTk, fileMap?)).toBaseIO with
    | .ok a => return .ok a
    | .error e => return .error e.toMessageData }

end ImportGraph
