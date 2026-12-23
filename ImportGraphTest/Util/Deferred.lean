module

public meta import ImportGraph.Util.Deferred
public meta import Lean.Elab.Command

open ImportGraph Lean

meta def showRun (d : Deferred String) (fileMap? : Option FileMap := none) : IO String := do
  match ← d.run (← IO.CancelToken.new) fileMap? with
  | .ok s => return s!"ok: {s}"
  | .error msg => return s!"error: {← msg.toString}"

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

-- The computation sees the messages and info trees there were when it was captured. Those it adds
-- are discarded after each run.
/-- info: ("ok: messages: 2, info trees: 2", "ok: messages: 2, info trees: 2", 1, 1) -/
#guard_msgs in #eval show CoreM _ from do
  let addBoth : CoreM Unit := do
    logInfo "a message"
    Elab.pushInfoLeaf <| .ofFieldRedeclInfo { stx := .missing }
  let count : CoreM (Nat × Nat) := do
    return ((← get).messages.toArray.size, (← Elab.getInfoTrees).size)
  let saved ← get
  set { saved with messages := {}, infoState := {} }
  addBoth
  let d ← Deferred.ofCoreM do
    addBoth
    let (messages, infoTrees) ← count
    return s!"messages: {messages}, info trees: {infoTrees}"
  let result := (← showRun d, ← showRun d, ← count)
  set saved
  return result

-- A run can be given the text its file has by then.
/-- info: ("ok: before", "ok: after") -/
#guard_msgs in #eval show CoreM _ from do
  let d ← withReader ({ · with fileMap := .ofString "before" }) <|
    Deferred.ofCoreM do return (← getFileMap).source
  return (← showRun d, ← showRun d (some (.ofString "after")))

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

