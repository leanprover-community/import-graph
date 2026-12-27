/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

import Std.Data.Iterators.Combinators.Drop

/-!
# Additional utilities on `String`
-/

/--
Abbreviates `s` to at most `lineLimit?` lines (default 2) of at most `charLimit?` characters
(default 20) each. (A limit of `none` means no limit.)

* A line which is cut short is ended with `etc` (default `...`). This counts towards
  `charLimit?`, so all lines (except maybe `linesLeftEtc?`) are under `charLimit?`.
* If there are too many lines, the last line of the preview is `linesLeftEtc? n`, where `n` is the
  number of lines of `s` which are not shown (always at least 2). This is assumed to be a single
  line; it counts towards `lineLimit?`, but is not subject to `charLimit?`.
* If there are too many lines, but `linesLeftEtc? n` is `none` or `lineLimit?` is 1 (so that
  `linesLeftEtc?` would leave no room for `s` itself), the last line shown ends with `etc` instead,
  even if it is already short enough.

Line endings are normalized to `\n`, and a final line ending is dropped.

Examples, with the default arguments unless specified:
* `"def foo := 1"` is unchanged.
* `"theorem foo : 1 + 1 = 2"` becomes `"theorem foo : 1 +..."`.
* `"def foo :=\n  1"` with `lineLimit? := some 1` becomes `"def foo :=..."`.
* `"a\nb\nc\nd"` becomes `"a\n[3 more lines...]"`.
* `"a\nb\nc\nd"` with `lineLimit? := some 3` becomes `"a\nb\n[2 more lines...]"`.
-/
public def String.Slice.preview (s : String.Slice)
    (charLimit? : Option Nat := some 20) (lineLimit? : Option Nat := some 2) (etc := "...")
    (linesLeftEtc? : Nat → Option String := fun n => s!"[{n} more lines...]") : String :=
  let etcLength := etc.positions.length
  -- Ends `line` with `etc` if it is too long or if `forceEtc := true`, staying within `charLimit`.
  let previewLine (line : String.Slice) (forceEtc := false) : String :=
    match charLimit? with
    | none => if forceEtc then s!"{line}{etc}" else line.copy
    | some charLimit =>
      if forceEtc || !(line.drop charLimit).isEmpty then
        s!"{line.take (charLimit - etcLength)}\
          {if etcLength > charLimit then etc.take charLimit else etc}"
      else
        line.copy
  let lines := s.lines
  let numLines := lines.length
  match lineLimit? with
  | none => lines.map (previewLine ·) |>.intercalateString "\n"
  | some 0 => ""
  | some (n + 1) =>
    if numLines ≤ n + 1 then
      lines.map (previewLine ·) |>.intercalateString "\n"
    else
      -- The first `n` lines are shown as usual; the last line of the preview says there are more.
      let init := lines.take n |>.map (previewLine ·)
      match if n = 0 then none else linesLeftEtc? (numLines - n) with
      | some linesLeftEtc => init.append [linesLeftEtc].iter |>.intercalateString "\n"
      | none =>
        let last := lines.drop n |>.take 1 |>.map (previewLine · (forceEtc := true))
        init.append last |>.intercalateString "\n"
