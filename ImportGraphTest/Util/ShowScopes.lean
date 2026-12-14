/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Util.ShowScopes

/-! # Tests for `#show_scopes` -/

namespace Foo.Bar
open Lean

-- The options in the scopes depend on how Lean is run, so we only check part of the output.
/--
info: [{ header := "Bar", currNamespace := Foo.Bar, openDecls := [Lean],
-/
#guard_msgs (whitespace := lax, substring := true) in
#show_scopes

end Foo.Bar
