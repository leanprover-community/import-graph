module

public meta import ImportGraph.Util.Deferred
public meta import Lean.Elab.Command

open ImportGraph Lean

/-! ## Cancelling calls -/

-- Calls are cancelled by number, whichever of the call and its cancellation comes first.
/-- info: [(false, true), (true, true), (false, false)] -/
#guard_msgs in #eval show IO _ from do
  let c ← CallCancellation.new
  -- Call 1 starts, then is cancelled.
  let tk1 ← c.token 1
  let before := ← tk1.isSet
  c.cancel 1
  -- Call 2 is cancelled before it starts.
  c.cancel 2
  let tk2 ← c.token 2
  -- Call 3 starts; a late cancellation of call 2 does not affect it.
  let tk3 ← c.token 3
  c.cancel 2
  return [(before, ← tk1.isSet), (← tk2.isSet, ← tk2.isSet), (← tk3.isSet, ← tk3.isSet)]

/-! ## Deferred computations -/

/-- Runs `d`, and shows its result or the error. -/
meta def showRun (d : Deferred String) : IO String := do
  return match ← d.run (← IO.CancelToken.new) with
    | .ok s => s!"ok: {s}"
    | .error msg => s!"error: {msg}"

-- The computation is run only when `run` is, each time it is.
/-- info: (0, 2) -/
#guard_msgs in #eval show CoreM _ from do
  let count ← IO.mkRef 0
  let d ← Deferred.ofCoreM (count.modify (· + 1))
  let before ← count.get
  discard <| d.run (← IO.CancelToken.new)
  discard <| d.run (← IO.CancelToken.new)
  return (before, ← count.get)

-- The computation is run in the context in which `ofCoreM` was run.
/-- info: "ok: 7" -/
#guard_msgs in #eval show CoreM _ from do
  showRun (← withOptions (maxRecDepth.set · 7) <| Deferred.ofCoreM do
    return toString (maxRecDepth.get (← getOptions)))

-- Setting the cancel token interrupts the computation wherever it checks for interruption.
/-- info: (false, true) -/
#guard_msgs in #eval show CoreM _ from do
  let finished ← IO.mkRef false
  let d ← Deferred.ofCoreM do
    for _ in [0:1000] do
      Core.checkSystem "test"
    finished.set true
  let cancelTk ← IO.CancelToken.new
  cancelTk.set
  let result ← d.run cancelTk
  return (← finished.get, result matches .error _)

/-- info: "error: boom" -/
#guard_msgs in #eval show CoreM _ from do
  showRun (← Deferred.ofCoreM (throwError "boom"))

