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

open ImportGraph

open Lean Elab Command

/-- `information < warning < error`. -/
def Lean.MessageSeverity.cmp (s₁ s₂ : MessageSeverity) : Ordering :=
  match s₁, s₂ with
  | .information, .information
  | .error, .error
  | .warning, .warning => .eq
  | .information, _ => .lt
  | .warning, .information => .gt
  | .warning, .error => .lt
  | .error, _ => .gt

-- `information < warning < error`
instance : Ord MessageSeverity := ⟨(·.cmp ·)⟩

/-- What `withNewMessages` should leave in the command state. -/
inductive NewMessages.Keep where
  | messagesAndInfo
  /-- Keeps `x`'s info trees and snapshot tasks, but removes the messages from both the log and the
  tasks, so that they are reported only through the result. -/
  | info
  /-- Restores the messages, snapshot tasks and info to the starting state. -/
  | nothing

/-- Removes the messages from every snapshot in the tree. -/
partial def Lean.Language.SnapshotTree.withoutDiagnostics
    : Language.SnapshotTree → Language.SnapshotTree
  | ⟨element, children⟩ =>
    ⟨{ element with diagnostics := .empty },
      children.map (·.map (sync := true) Lean.Language.SnapshotTree.withoutDiagnostics)⟩

/-- Runs `x` and also returns the messages it logged, including those reported asynchronously
through snapshot tasks (blocking on those tasks to finish).

`keep` determines what to leave in the resulting `CommandElabM` state (see `NewMessages.Keep`).
Effects of `x` on the command state not addressed by `keep` (such as contributions to the
environment) are always kept. -/
def withNewMessages (x : CommandElabM α) (keep : NewMessages.Keep := .messagesAndInfo) :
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
    match keep with
    | .messagesAndInfo =>
      modify fun s => { s with
        messages := savedMsgs ++ s.messages
        snapshotTasks := savedTasks ++ s.snapshotTasks }
    | .info =>
      modify fun s => { s with
        messages := savedMsgs
        snapshotTasks := savedTasks ++ s.snapshotTasks.map
          (·.map (sync := true) Lean.Language.SnapshotTree.withoutDiagnostics) }
    | .nothing =>
      modify fun s => { s with
        messages := savedMsgs
        snapshotTasks := savedTasks
        infoState := savedInfoState }

/-- Runs `x`, returning its messages (including blocking on those reported asynchronously) instead
of logging them, and keeping its info.

If any message has severity at *least* `resetThreshold`, instead resets the state to how it was
before `x` and returns `none` in place of `x`'s value. Exceptions thrown by `x` propagate. (Note
that e.g. `elabCommand` logs errors rather than throwing them.)

To avoid resetting at all, simply use `withNewMessages (keep := .info) x`.
-/
def withNewMessagesAndResetThreshold? (x : CommandElabM α)
    (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Option α × Array Message) := do
  let s ← get
  let (a, msgs) ← withNewMessages (keep := .info) x
  let msgs := msgs.reportedPlusUnreported.toArray
  if msgs.any fun msg => (compare msg.severity resetThreshold).isGE then
    set s
    return (none, msgs)
  return (some a, msgs)

/-- `withNewMessagesAndResetThreshold?` for `x : CommandElabM Unit`, returning `true` if `x`'s
effects were kept. -/
def withNewMessagesAndResetThreshold (x : CommandElabM Unit)
    (resetThreshold : MessageSeverity := .error)
    : CommandElabM (Bool × Array Message) := do
  let (kept?, msgs) ← withNewMessagesAndResetThreshold? x resetThreshold
  return (kept?.isSome, msgs)

/-- Elaborates `cmd` with `withNewMessagesAndResetThreshold`. (Note that `elabCommand` logs errors
rather than throwing them.) -/
@[inline] def elabWithNewMessagesAndResetThreshold? (cmd : Syntax)
    (resetThreshold : MessageSeverity := .error) : CommandElabM (Bool × Array Message) :=
  withNewMessagesAndResetThreshold (elabCommand cmd) resetThreshold

/-- Adds `note` to the end of `msg` (see `MessageData.note`). -/
def Lean.Message.note (msg : Message) (note : MessageData) : Message :=
  { msg with data := msg.data ++ .note note }

/-- Re-logs an already-logged `msg : Message` at `ref` instead. If `ref` has no position, this uses
the current ref. (Note that `logAt` would process `msg.data` a second time.)

This is useful when `Message`s have beeen captured from some action; see `withNewMessages`. -/
def Lean.Message.relogAt (ref : Syntax) (msg : Message) : CommandElabM Unit := do
  let fileMap ← getFileMap
  let ref := replaceRef ref (← getRef)
  let pos := ref.getPos?.getD 0
  logMessage { msg with
    pos := fileMap.toPosition pos
    endPos := fileMap.toPosition (ref.getTailPos?.getD pos) }

/-- Checks both `reported` and `unreported` messages. -/
def Lean.MessageLog.isEmpty (log : MessageLog) : Bool :=
  log.reported.isEmpty && log.unreported.isEmpty

end ImportGraph
