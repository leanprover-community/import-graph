/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public import Lean.CoreM

/-!
# Deferred, cancellable computations

* `Deferred α` is a `CoreM` computation captured in one context and run later, e.g. when a widget
  is clicked, with a cancel token which interrupts it.
* `CallCancellation` lets a client cancel numbered calls of an RPC method with requests of its own,
  while still getting the responses of the calls it cancelled.
-/

open Lean

public section

namespace ImportGraph

/-- A computation of an `α`, captured in some `CoreM` context, which can be run later. -/
structure Deferred (α : Type) where
  /-- Runs the computation, returning its result or why it failed. It is interrupted (and fails)
  once `cancelTk` is set, wherever it checks for interruption (e.g. `Core.checkSystem`, which most
  of Lean's metaprograms call regularly). -/
  run (cancelTk : IO.CancelToken) : IO (Except String α)

/-- The computation `x`, to be run later in the context in which `ofCoreM` itself is run: with the
same environment, options and file map, for instance. Only its result is kept: messages which it
logs are discarded.

As in `Core.wrapAsync`, `x` gets its own name generators, so that the names it generates do not
clash with those generated after `ofCoreM`. It is cancelled by the token given to `Deferred.run`,
not by the cancellation of the elaboration it was captured in, and its heartbeats are counted from
when it starts. -/
def Deferred.ofCoreM {α : Type} (x : CoreM α) : CoreM (Deferred α) := do
  let (childNGen, parentNGen) := (← getNGen).mkChild
  setNGen parentNGen
  let (childDeclNGen, parentDeclNGen) := (← getDeclNGen).mkChild
  setDeclNGen parentDeclNGen
  let st := { (← get) with ngen := childNGen, auxDeclNGen := childDeclNGen }
  let ctx ← read
  return { run := fun cancelTk => do
    let ctx := { ctx with cancelTk? := some cancelTk, initHeartbeats := ← IO.getNumHeartbeats }
    match ← (x.run ctx st).toBaseIO with
    | .ok (a, _) => return .ok a
    | .error e => return .error (← e.toMessageData.toString) }

/-- The cancellation of the calls of an RPC method made on behalf of one client object, such as a
widget. The client numbers its calls in increasing order, and cancels one with a request of its
own, which sets the call's cancel token (see `token`). The cancelled call still responds, so the
client can learn what it did before it saw the cancellation.

Cancelling with a request of its own, rather than with an LSP `$/cancelRequest` of the call, is
what lets the call respond: the Lean server answers a request cancelled that way with an error,
whatever its handler returns.

Prior art: ProofWidgets' `server_rpc_method_cancellable` (`ProofWidgets/Cancellable.lean`) also
cancels with a request of its own. We follow it in that, but diverge for calls which have effects,
which ProofWidgets' calls, computing HTML, do not:

* The client keeps waiting for a cancelled call's response, since the call may have had effects
  before it saw the cancellation. ProofWidgets forgets a cancelled call, and its response with it.
* The call is cancelled through a cancel token, which `Deferred.run` passes to `CoreM`, so that
  `Core.checkSystem` notices it. ProofWidgets cancels the call's task with `IO.cancel`, which only
  `IO.checkCanceled` notices.
* The client waits for the response to the call itself, rather than polling for it, and the
  cancellation belongs to the client object (e.g. kept in its RPC session with `WithRpcRef`),
  rather than to a global registry. -/
structure CallCancellation where
  /-- The number of the latest call that `token` has been asked about, with its cancel token. -/
  latest : IO.Ref (Nat × IO.CancelToken)

namespace CallCancellation

/-- A cancellation for a new client object. -/
def new : BaseIO CallCancellation := do
  return { latest := ← IO.mkRef (0, ← IO.CancelToken.new) }

/-- The cancel token of call number `call`. The call and its cancellation may ask for it in either
order, so whichever asks first makes it. A call older than the latest gets a token of its own,
which nothing sets. -/
def token (c : CallCancellation) (call : Nat) : BaseIO IO.CancelToken := do
  let (latest, tk) ← c.latest.get
  if call == latest then return tk
  let tk ← IO.CancelToken.new
  if call > latest then c.latest.set (call, tk)
  return tk

/-- Cancels call number `call`, whether or not it has started. -/
def cancel (c : CallCancellation) (call : Nat) : BaseIO Unit := do
  (← c.token call).set

end CallCancellation

end ImportGraph
