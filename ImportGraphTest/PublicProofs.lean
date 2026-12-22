module

public import ImportGraphTest.PublicProofs.Facade
meta import ImportGraphTest.PublicProofs.Check

/-! Downstream libraries can re-export the tools without re-exporting any ImportGraph proofs. -/

run_cmd ImportGraphTest.PublicProofs.checkNoPublicProofs
