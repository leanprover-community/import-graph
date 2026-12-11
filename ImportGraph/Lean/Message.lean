/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.Elab.Command

/-! # Extra utilities for messages and message logs -/

public section

namespace ImportGraph

open Lean Elab Command

/-- Runs `x` and also returns the messages it logged, including those reported asynchronously
through snapshot tasks (waiting for those tasks to finish).

If `keepNewMessages := false`, restores `x`'s messages, snapshot tasks, and info to the starting
state, but does not restore other effects of `x` on the command state (such as contributions to the
environment). -/
def withNewMessages (x : CommandElabM α) (keepNewMessagesAndInfo := true) :
    CommandElabM (α × MessageLog) := do
  let savedInfoState ← getInfoState
  let (savedMsgs, savedTasks) ← modifyGet fun s =>
    ((s.messages, s.snapshotTasks), { s with messages := {}, snapshotTasks := #[] })
  try
    -- Don't forward `snap?`, so `x` cannot report through the incremental snapshot.
    let a ← withReader ({ · with snap? := none }) x
    let newMsgs := (← get).snapshotTasks.foldl (init := (← get).messages) fun log t =>
      log ++ t.get.getAll.foldl (· ++ ·.diagnostics.msgLog) .empty
    return (a, newMsgs)
  finally
    if keepNewMessagesAndInfo then
      modify fun s => { s with
        messages := savedMsgs ++ s.messages
        snapshotTasks := savedTasks ++ s.snapshotTasks }
    else
      modify fun s => { s with
        messages := savedMsgs
        snapshotTasks := savedTasks
        infoState := savedInfoState }

/-- Checks both `reported` and `unreported` messages. -/
def Lean.MessageLog.isEmpty (log : MessageLog) : Bool :=
  log.reported.isEmpty && log.unreported.isEmpty

end ImportGraph
