module

public import Lean

/-!
A check that the environment exports no proofs declared in the `importGraph` package.
-/

public section

namespace ImportGraphTest.PublicProofs

open Lean Elab Command Meta

/-- Fail if the exported environment contains a named proof from the `importGraph` package. -/
def checkNoPublicProofs : CommandElabM Unit := liftTermElabM do
  let env ← getEnv
  let publicEnv := env.setExporting true
  let mut proofs := #[]
  for (name, info) in env.constants do
    if isPrivateName name || (publicEnv.find? name).isNone then continue
    let some moduleIdx := env.getModuleIdxFor? name | continue
    unless env.getModulePackageByIdx? moduleIdx == some "importGraph" do continue
    if ← isProp info.type then
      proofs := proofs.push name
  unless proofs.isEmpty do
    let names := proofs.qsort (·.toString < ·.toString)
    throwError "`public meta import ImportGraph.Tools` exports {names.size} ImportGraph proofs:\n\
      {"\n".intercalate (names.toList.map toString)}"

end ImportGraphTest.PublicProofs
