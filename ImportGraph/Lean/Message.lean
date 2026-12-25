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

-- Ordered by constructor: `information < warning < error`.
deriving instance Ord for MessageSeverity

-- What `withNewMessages` keeps of `x`'s messages and info.
inductive NewMessages.Keep where
  | messagesAndInfo
  -- Keeps `x`'s info trees and snapshot tasks, but removes the messages from both the log and the
  -- tasks, so that they are reported only through the result.
  | info
  -- Restores the messages, snapshot tasks and info to the starting state.
  | nothing

-- Removes the messages from every snapshot in the tree, keeping everything else.
partial def Lean.Language.SnapshotTree.withoutDiagnostics :
    Language.SnapshotTree → Language.SnapshotTree
  | ⟨element, children⟩ =>
    ⟨{ element with diagnostics := .empty },
      children.map (·.map (sync := true) Lean.Language.SnapshotTree.withoutDiagnostics)⟩

/-- Runs `x` and also returns the messages it logged, including those reported asynchronously
through snapshot tasks (waiting for those tasks to finish).

`keep` determines what is kept of `x`'s messages and info (see `NewMessages.Keep`). Other effects of
`x` on the command state (such as contributions to the environment) are always kept. -/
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

-- Runs `x`, returning its messages (including those reported asynchronously) instead of logging
-- them, and keeping its info. If any message has severity at least `resetThreshold`, instead
-- resets the state to how it was before `x` and returns `none` in place of `x`'s value. Exceptions
-- thrown by `x` propagate. (Note that `elabCommand` logs errors rather than throwing them.)
def observingMessages? (x : CommandElabM α) (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Option α × Array Message) := do
  let s ← get
  let (a, msgs) ← withNewMessages (keep := .info) x
  let msgs := msgs.reportedPlusUnreported.toArray
  if msgs.any fun msg => (compare msg.severity resetThreshold).isGE then
    set s
    return (none, msgs)
  return (some a, msgs)

-- `observingMessages?` for `x : CommandElabM Unit`, returning whether `x`'s effects were kept.
def observingMessages (x : CommandElabM Unit) (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Bool × Array Message) := do
  let (kept?, msgs) ← observingMessages? x resetThreshold
  return (kept?.isSome, msgs)

-- Elaborates `cmd` with `observingMessages`. (`elabCommand` logs errors rather than throwing them.)
def elabObservingMessages (cmd : Syntax) (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Bool × Array Message) :=
  observingMessages (elabCommand cmd) resetThreshold

-- `elabObservingMessages` on an optional command, returning it if it was kept.
def elabObservingMessages? {k} (cmd? : Option (TSyntax k))
    (resetThreshold : MessageSeverity := .error) :
    CommandElabM (Option (TSyntax k) × Array Message) := do
  let some cmd := cmd? | return (none, #[])
  let (kept, msgs) ← elabObservingMessages cmd resetThreshold
  return (if kept then cmd? else none, msgs)

-- Logs `msg`, which was logged before, at `ref` instead, with `note` added to it. If it already is
-- somewhere inside of `within`, it stays there. If `ref` has no position, this uses the current
-- ref. (Note that `logAt` would process `msg.data` a second time.)
def relogAt (ref : Syntax) (msg : Message) (note : MessageData := m!"")
    (within : Syntax := .missing) : CommandElabM Unit := do
  let msg := { msg with data := msg.data ++ note }
  let fileMap ← getFileMap
  if within.getRange?.any (·.contains (fileMap.ofPosition msg.pos)) then logMessage msg else
    let ref := replaceRef ref (← getRef)
    let pos := ref.getPos?.getD 0
    logMessage { msg with
      pos := fileMap.toPosition pos
      endPos := fileMap.toPosition (ref.getTailPos?.getD pos) }

/-- Checks both `reported` and `unreported` messages. -/
def Lean.MessageLog.isEmpty (log : MessageLog) : Bool :=
  log.reported.isEmpty && log.unreported.isEmpty

end ImportGraph
