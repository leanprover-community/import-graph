module

public import ImportGraph.Splice.Scope.Capsule.Basic.Section
public import Lean.Elab.Command
public import ImportGraph.Lean.Scope

open Lean Meta Elab Command

public section

namespace ImportGraph.Splice

open ImportGraph ImportGraph.Splice

namespace Lean.Elab.Command.Scope

@[inline] def captureSections (s : Scope) :
    ScopeCapsule.Section :=
  { s with isExposed := s.isExposed }
