/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Widget.LinkDisplay

/-!
# A "copy to clipboard" infoview widget

`copyToClipboard` creates a `MessageData` widget that copies a string to the clipboard when
clicked. It is displayed as a `LinkDisplay`: a clickable codicon, clickable text, or both.
-/

open Lean Server

public meta section

namespace ImportGraph.Widget

/--
Props for the copy widget.

* `display`: how the widget is displayed.
* `icon`: the codicon shown while idle.
* `hoverText`: the text shown on hover while idle.
* `copyText`: the string written to the clipboard on click.
-/
structure CopyProps where
  display : LinkDisplay
  icon : String
  hoverText : String
  copyText : String
  deriving Server.RpcEncodable

/-- The copy-to-clipboard widget. Renders `display` as a link which copies `copyText` when
clicked, following the conventions in `ImportGraph.Widget.LinkDisplay`. -/
@[widget_module]
def Copy : Widget.Module where javascript := r#"
import * as React from 'react'
const h = React.createElement

export default function ({ display, icon, hoverText, copyText }) {
  const states = {
    idle:   { iconName: icon,    title: hoverText },
    copied: { iconName: 'check', title: 'Copied!',    linger: 1000 },
    failed: { iconName: 'error', title: 'Copy failed; see console', linger: 3000,
      color: 'var(--vscode-errorForeground)' },
  }
  const [status, setStatus] = React.useState('idle')
  const timer = React.useRef(null)

  // Flash the state for 'copied' or 'failed' briefly, then fall back to 'idle'.
  const flash = action => {
    setStatus(action)
    clearTimeout(timer.current)
    timer.current = setTimeout(() => setStatus('idle'), states[action].linger ?? 1000)
  }

  const onClick = async () => {
    try {
      // Called synchronously in the click handler, so it still counts as a
      // user gesture; awaiting afterwards is fine. The catch covers both a
      // rejected write (permission denied, document not focused) and a
      // synchronous throw when navigator.clipboard is undefined.
      await navigator.clipboard.writeText(copyText)
      flash('copied')
    } catch (e) {
      console.warn('Lean widget ImportGraph.Widget.copyToClipboard failed to copy to clipboard:', e)
      flash('failed')
    }
  }

  React.useEffect(() => () => clearTimeout(timer.current), [])

  const { iconName, title, color } = states[status]
  const iconClass = 'font-codicon codicon codicon-' + iconName
  const style = color ? { color } : undefined

  // Icon-only: the codicon is the link.
  if (display === 'iconOnly')
    return h('a', { onClick, title, style, className: 'link pointer dim ' + iconClass })

  // Link text, preceded by the codicon if asked for, or if there is a status to show.
  const showIcon = display.hasIcon || status !== 'idle'
  return h('a', { onClick, title, style, className: 'link pointer dim' },
    showIcon && h('span', { className: iconClass }),
    showIcon && ' ',
    display.text)
}
"#

/-- Builds a `MessageData` widget which copies `copyText` to the clipboard when clicked.

* `display` is how the widget is displayed (see `LinkDisplay`): by default, just a codicon. A
  `String` is displayed as text preceded by the codicon.
* `icon` is the codicon shown while idle: by default, `copy`. It turns into a check once the text
  has been copied.
* `hoverText` is the text shown on hover while idle: by default, "Copy to clipboard".

Use as e.g. `let msg ← copyToClipboard "text to be copied" (display := "(click to copy!)")`. -/
def copyToClipboard (copyText : String) (display : LinkDisplay := .iconOnly)
    (icon := "copy") (hoverText := "Copy to clipboard") : CoreM MessageData := do
  let props : CopyProps := { display, icon, hoverText, copyText }
  return .ofWidget
    (← Widget.WidgetInstance.ofHash Copy.javascriptHash <| Server.RpcEncodable.rpcEncode props)
    m!"[click-to-copy]{if let some text := display.text? then m!" {text}\n" else m!" "}\
      {m!"(Will copy:{indentD copyText})"}"

end ImportGraph.Widget
