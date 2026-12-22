/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.CoreM
public import Std.Data.HashMap

/-!
# Deferred, cancellable computations

* `Deferred α` is a `CoreM` computation captured in one context and run later, e.g. when a widget
  is clicked, with a cancel token which interrupts it.
* `CallCancellation` lets a client cancel calls of an RPC method with requests of its own, while
  still getting the responses of the calls it cancelled.
-/

open Lean

public section

namespace ImportGraph

/-- A computation of an `α`, captured in some `CoreM` context, which can be run later. -/
structure Deferred (α : Type) where
  /-- Runs the computation, returning its result or why it failed. It is interrupted (and fails)
  once `cancelTk` is set, wherever it checks for interruption (e.g. `Core.checkSystem`, which most
  of Lean's metaprograms call regularly). If `fileMap?` is given, the computation sees it as the
  text of its file (`getFileMap`), rather than the text when it was captured: e.g. the document's
  text as it is when a widget is clicked. -/
  run (cancelTk : IO.CancelToken) (fileMap? : Option FileMap := none) : IO (Except String α)

/-- The computation `x`, to be run later in the context in which `ofCoreM` itself is run: with the
same environment, options and file map (unless a run is given another), for instance. Only its
result is kept: messages, traces and info trees which it produces are discarded.

This is `Core.wrapAsync`, which gives `x` its own name generators, so that the names it generates do
not clash with those generated after `ofCoreM`, and discards its final state. It differs in four
ways, each marked below, since the computation is run later, perhaps several times, rather than at
once in another thread:

* Each run gets its own cancel token, the one given to `Deferred.run`, rather than one fixed when
  the computation is captured. (It is not cancelled with the elaboration it was captured in.)
* A run's heartbeats are counted from its start, rather than from the start of the elaboration it
  was captured in.
* The messages, traces, info trees and other output which elaboration has collected before
  `ofCoreM` are not captured, since they would be kept alive for as long as the computation is.
* A run can be given the text its file has by then, as its file map. -/
def Deferred.ofCoreM {α : Type} (x : CoreM α) : CoreM (Deferred α) := do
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
    | .error e => return .error (← e.toMessageData.toString) }

/-- The cancellation of the calls of an RPC method made on behalf of one client object, such as a
widget. The client gives each call an ID, and cancels a call with a request of its own, naming its
ID, which sets the call's cancel token (see `token`). The cancelled call still responds, so the
client can learn what it did before it saw the cancellation.

Cancelling with a request of its own, rather than with an LSP `$/cancelRequest` of the call, is
what lets the call respond: the Lean server answers a request cancelled that way with an error,
whatever its handler returns.

The client chooses the IDs, as in LSP's own `$/cancelRequest`, which names a request by the ID its
client gave it. So the client can cancel a call before the call has even reached the server, and
the call and its cancellation may arrive in either order. The IDs need only be unique among the
calls of one object which are in progress at once, so random ones will do; but the same object may
be shown by several widgets (e.g. in several infoviews), so they must not merely count.

Prior art: ProofWidgets' `server_rpc_method_cancellable` (`ProofWidgets/Cancellable.lean`) also
cancels with a request of its own. We follow it in that, but diverge:

* The client chooses the IDs. In ProofWidgets, the server does: the call returns one at once, the
  client polls with it for the result, and it cannot cancel the call until then.
* The client keeps waiting for a cancelled call's response, since the call may have had effects
  before it saw the cancellation. ProofWidgets forgets a cancelled call, and its response with it;
  its calls compute HTML, which has no effects.
* The call is cancelled through a cancel token, which `Deferred.run` passes to `CoreM`, so that
  `Core.checkSystem` notices it. ProofWidgets cancels the call's task with `IO.cancel`, which only
  `IO.checkCanceled` notices.
* The cancellation belongs to the client object (e.g. kept in its RPC session with `WithRpcRef`),
  rather than to a global registry. -/
structure CallCancellation where
  /-- The cancel tokens of the calls in progress (or cancelled before they started), by ID. -/
  tokens : IO.Ref (Std.HashMap String IO.CancelToken)

namespace CallCancellation

/-- A cancellation for a new client object. -/
def new : BaseIO CallCancellation := do
  return { tokens := ← IO.mkRef {} }

/-- The cancel token of the call `id`. The call and its cancellation may ask for it in either
order, so whichever asks first makes it. -/
def token (c : CallCancellation) (id : String) : BaseIO IO.CancelToken := do
  let fresh ← IO.CancelToken.new
  c.tokens.modifyGet fun tokens => match tokens[id]? with
    | some tk => (tk, tokens)
    | none => (fresh, tokens.insert id fresh)

/-- Cancels the call `id`, whether or not it has started. -/
def cancel (c : CallCancellation) (id : String) : BaseIO Unit := do
  (← c.token id).set

/-- Forgets the call `id`, once it has finished. A cancellation of a call which never starts, or
which arrives after the call has finished, is not forgotten; such cancellations should be rare. -/
def finish (c : CallCancellation) (id : String) : BaseIO Unit :=
  c.tokens.modify (·.erase id)

end CallCancellation

end ImportGraph
