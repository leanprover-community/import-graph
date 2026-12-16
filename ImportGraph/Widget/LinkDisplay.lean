/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import Lean.Widget.UserWidget

/-!
# How clickable widgets are displayed

`LinkDisplay` says how a widget which does something when clicked, such as `copyToClipboard` or
`editLink`, is displayed: as text, with or without a preceding codicon, or as a codicon alone.

The codicon itself is not part of `LinkDisplay`. Each function which takes a `LinkDisplay` chooses
a sensible default codicon for what it does (e.g. `copy` or `edit`), so that callers need not name
one, and takes an `icon` argument for callers who want a different one. Codicons are named as at
https://microsoft.github.io/vscode-codicons/dist/codicon.html; a name which is not a codicon
renders as nothing. Likewise, each such function has a default for the text shown on hover, and
takes a `hoverText` argument to override it.

Widgets which render a `LinkDisplay` follow these conventions:

* With `.iconOnly`, the codicon is itself the clickable link.
* The codicon shows the widget's status (e.g. a check once it has done its job). Whenever the status
  is not idle, the codicon is shown, even with `.text s (hasIcon := false)`.
* Codicons have the infoview's `font-codicon` class, which sizes and aligns them with editor text.
* The codicon, hover text and color for each status are given by one table. While idle, the
  codicon and hover text are the ones the caller chose.
-/

open Lean

public meta section

namespace ImportGraph.Widget

/-- How a clickable widget is displayed: as text, with or without a preceding codicon, or as a
codicon alone. The codicon is chosen separately; see the module documentation.

Unlike e.g. an `Option String` for the text and a `hasIcon : Bool`, this cannot describe a widget
which displays nothing at all. -/
inductive LinkDisplay where
  /-- Displays `s`, preceded by a codicon if `hasIcon` is true.

  `(s : LinkDisplay)` is `.text s`, with a codicon. -/
  | text (s : String) (hasIcon := true)
  /-- Displays just a codicon. -/
  | iconOnly
  deriving Inhabited, BEq, Repr

namespace LinkDisplay

instance : Coe String LinkDisplay where
  coe s := .text s

/-- The text displayed, if any. -/
def text? : LinkDisplay → Option String
  | .text s _ => s
  | .iconOnly => none

/-- Encodes `.text s hasIcon` as `{"text": s, "hasIcon": hasIcon}` and `.iconOnly` as
`"iconOnly"`. -/
instance : ToJson LinkDisplay where
  toJson
    | .text s hasIcon => Json.mkObj [("text", s), ("hasIcon", hasIcon)]
    | .iconOnly => "iconOnly"

instance : FromJson LinkDisplay where
  fromJson? json := do
    if json == "iconOnly" then return .iconOnly
    return .text (← json.getObjValAs? String "text") (← json.getObjValAs? Bool "hasIcon")

end LinkDisplay

end ImportGraph.Widget
