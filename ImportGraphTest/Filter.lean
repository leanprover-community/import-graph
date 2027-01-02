import ImportGraph.Graph.Filter

open Lean

private def sampleGraph : NameMap (Array Name) :=
  ({} : NameMap (Array Name))
    |>.insert `A #[`B, `ExternalFiltered]
    |>.insert `B #[`C]
    |>.insert `C #[]

-- `B` and `ExternalFiltered` are filtered out (`filter n == true`).
-- `B` bridges `A -> C`, while `ExternalFiltered` is absent as a key in `sampleGraph`
-- and must be treated as having no outgoing edges rather than panicking.
private def filteredSample : NameMap (Array Name) :=
  sampleGraph.filterGraph (fun n => n == `B || n == `ExternalFiltered)

#guard filteredSample.find? `A == some #[`C]
#guard filteredSample.find? `B == none
#guard filteredSample.find? `C == some #[]

-- With two consecutive filtered nodes `B1 -> B2 -> C` and a replacement node,
-- `A` gains an edge to the replacement in addition to `C`.
private def chainGraph : NameMap (Array Name) :=
  ({} : NameMap (Array Name))
    |>.insert `A #[`B1]
    |>.insert `B1 #[`B2]
    |>.insert `B2 #[`C]
    |>.insert `C #[]

private def filteredWithRepl : NameMap (Array Name) :=
  chainGraph.filterGraph (fun n => n == `B1 || n == `B2) (replacement := some `Repl)

#guard filteredWithRepl.find? `A == some #[`Repl, `C]
#guard filteredWithRepl.find? `Repl == some #[`B2, `C]
#guard filteredWithRepl.find? `B1 == none
#guard filteredWithRepl.find? `B2 == none
