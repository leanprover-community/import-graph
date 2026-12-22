module

public meta import ImportGraph.Util.Deferred
public meta import Lean.Elab.Command

open ImportGraph Lean

/-! ## Cancelling calls -/

-- Calls are cancelled by ID, whichever of the call and its cancellation comes first, and the
-- cancellation of one call does not affect another.
/-- info: [(false, true), (true, true), (false, false)] -/
#guard_msgs in #eval show IO _ from do
  let c ← CallCancellation.new
  -- Call `a` starts, then is cancelled.
  let tkA ← c.token "a"
  let before := ← tkA.isSet
  c.cancel "a"
  -- Call `b` is cancelled before it starts.
  c.cancel "b"
  let tkB ← c.token "b"
  -- Call `c` runs alongside; cancelling `b` again does not affect it.
  let tkC ← c.token "c"
  c.cancel "b"
  return [(before, ← tkA.isSet), (← tkB.isSet, ← tkB.isSet), (← tkC.isSet, ← tkC.isSet)]

-- Once a call has finished, its ID is forgotten: a new call with the same ID starts afresh.
/-- info: (true, false) -/
#guard_msgs in #eval show IO _ from do
  let c ← CallCancellation.new
  c.cancel "a"
  let cancelled ← (← c.token "a").isSet
  c.finish "a"
  return (cancelled, ← (← c.token "a").isSet)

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

-- A run can be given the text its file has by then.
/-- info: ("ok: before", "ok: after") -/
#guard_msgs in #eval show CoreM _ from do
  let d ← withReader ({ · with fileMap := .ofString "before" }) <|
    Deferred.ofCoreM do return (← getFileMap).source
  let cancelTk ← IO.CancelToken.new
  let display (r : Except String String) := match r with | .ok s => s!"ok: {s}" | .error e => e
  return (display (← d.run cancelTk), display (← d.run cancelTk (some (.ofString "after"))))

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

