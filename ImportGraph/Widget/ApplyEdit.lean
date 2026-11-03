/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import Lean.Widget.UserWidget

/-!
# An "apply workspace edit" infoview widget

`applyEditLink` creates a `MessageData` widget that applies an `Lsp.WorkspaceEdit` when clicked.
Unlike Lean's "Try this" widget, the edit may touch files other than the current one, including
creating new files.

## Why the edit goes through the server

The infoview's own `EditorApi.applyEdit` cannot be used for this: in VS Code it silently drops any
edit which is not a text edit to exactly one file open in a visible editor (vscode-lean4 #702), and
it does not report whether the edit was applied. Instead, the widget calls the RPC method
`applyEditViaServer`, which sends a `workspace/applyEdit` request to the editor and returns the
editor's response, so that the widget can tell the user whether the edit was applied.

## Avoiding bad overwrites

The server cannot see the editor's contents of files other than the current one, so text edits to
other files are computed against what is on disk, which may differ from unsaved contents in the
editor. To guard against this:

* `Lsp.WorkspaceEdit.createFile` creates a file without overwriting it: `applyEditViaServer` does
  not send the edit if the file already exists, and if the file is created in the meantime, the
  editor refuses the whole edit.
* `Lsp.WorkspaceEdit.requireConfirmation` asks the editor to show the user the edit before applying
  it. (VS Code shows a preview of the change against the editor's current contents.) This is the
  only guard against a text edit to a file whose contents have changed, which the editor applies
  without complaint.
* Once an edit has been applied, the widget can no longer be clicked, so the edit is not applied
  twice.

VS Code never says why it did not apply an edit, so `applyEditViaServer` guesses the reason from
the edit itself; see `guessNotAppliedReason?`.
-/

open Lean Server

public meta section

namespace Lean.Lsp

/-- The response to a `workspace/applyEdit` request.

[reference](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#applyWorkspaceEditResult)

TODO: upstream to Lean core, which only has `ApplyWorkspaceEditParams`. -/
structure ApplyWorkspaceEditResult where
  /-- Whether the edit was applied. -/
  applied : Bool
  /-- An optional human-readable reason why the edit was not applied. -/
  failureReason? : Option String := none
  /-- The index of the change in `documentChanges` that failed, if the client reports it. -/
  failedChange? : Option Nat := none
  deriving Inhabited, ToJson, FromJson

/-- Annotates the given `DocumentChange` (and all of its edits, if applicable) with `id`.
Overwrites any existing annotations. -/
def DocumentChange.annotateWith (id : String) : DocumentChange → DocumentChange
  | .create c => .create { c with annotationId? := id }
  | .rename r => .rename { r with annotationId? := id }
  | .delete d => .delete { d with annotationId? := id }
  | .edit e => .edit { e with edits := e.edits.map ({ · with annotationId? := id }) }

namespace WorkspaceEdit

/-- A workspace edit which creates the file at `uri` with contents `content`.

The file is not overwritten: if it already exists, the editor refuses the whole edit. -/
def createFile (uri : DocumentUri) (content : String) : WorkspaceEdit where
  documentChanges? := some #[
    .create { uri },
    .edit {
      textDocument := { uri, version? := none }
      edits := #[{ range := ⟨⟨0, 0⟩, ⟨0, 0⟩⟩, newText := content }] }]

/-- A workspace edit which inserts `text` at `pos` in the existing file at `uri`.

Note that `pos` refers to the contents of the file in the editor at the time the edit is applied,
which may differ from its contents on disk. Consider using `requireConfirmation`. -/
def insertText (uri : DocumentUri) (pos : Position) (text : String) : WorkspaceEdit where
  documentChanges? := some #[
    .edit {
      textDocument := { uri, version? := none }
      edits := #[{ range := ⟨pos, pos⟩, newText := text }] }]

/-- Moves the text edits in `edit.changes?` into `edit.documentChanges?`, as unversioned
`TextDocumentEdit`s after the existing document changes.

Clients which support `documentChanges` may ignore `changes` when both are present
(vscode-languageclient does), and vscode-languageclient drops the annotations of edits in
`changes`. -/
def toDocumentChanges (edit : WorkspaceEdit) : WorkspaceEdit :=
  match edit.changes? with
  | none => edit
  | some changes =>
    let documentChanges := changes.foldl (init := edit.documentChanges?.getD #[])
      fun acc uri edits => acc.push <| .edit { textDocument := { uri, version? := none }, edits }
    { edit with
      changes? := none
      documentChanges? := some documentChanges }

/-- Annotates every change in `edit` with the change annotation `id`, which is given the `label`,
`needsConfirmation` flag and `description?`. Overwrites any existing annotations of the changes.

Moves `changes?` into `documentChanges?` if necessary first (see `toDocumentChanges`), since
annotations of edits in `changes?` may be ignored. -/
def annotateWith (id : String) (edit : WorkspaceEdit) (label : String)
    (needsConfirmation := false)
    (description? : Option String := none) : WorkspaceEdit :=
  let edit := edit.toDocumentChanges
  { edit with
    documentChanges? := edit.documentChanges?.map (·.map (·.annotateWith id))
    changeAnnotations? := some <| (edit.changeAnnotations?.getD ∅).insert id
      { label, needsConfirmation, description? } }

/-- The annotation ID used by `requireConfirmation`. -/
def confirmationAnnotationId : String := "ImportGraph.needsConfirmation"

/-- Marks every change in `edit` as needing confirmation by the user before it is applied, with the
given `label` and `description?`. See `annotateWith`.

If the editor does not support change annotations, `applyEditViaServer` refuses to send the edit
instead of applying it without confirmation. -/
@[inline] def requireConfirmation (edit : WorkspaceEdit) (label : String)
    (description? : Option String := none) : WorkspaceEdit :=
  edit.annotateWith confirmationAnnotationId label true description?

/-- Serializes `edit`, writing `"version": null` into every `textDocument` which has no version.

TODO: remove once Lean core does this itself. `ToJson VersionedTextDocumentIdentifier` omits
`version` when `version? = none`, but LSP's `OptionalVersionedTextDocumentIdentifier` (which is what
`TextDocumentEdit.textDocument` is) requires `version : integer | null`. vscode-languageclient
checks this, and throws on a `TextDocumentEdit` without a `version`. -/
def toJsonWithNullVersions (edit : WorkspaceEdit) : Json := Id.run do
  let json := toJson edit
  let .ok (changes : Array Json) := json.getObjValAs? (Array Json) "documentChanges" | return json
  let changes := changes.map fun change =>
    match change.getObjVal? "textDocument" with
    | .ok doc => if (doc.getObjVal? "version").isOk then change else
        change.setObjVal! "textDocument" (doc.setObjVal! "version" .null)
    | .error _ => change
  return json.setObjVal! "documentChanges" (toJson changes)

/-- Whether some change in `edit` needs confirmation by the user. -/
def needsConfirmation (edit : WorkspaceEdit) : Bool :=
  edit.changeAnnotations?.any (·.any fun _ a => a.needsConfirmation)

/-- Returns a reason why a client with capabilities `caps` cannot apply `edit` as intended, or
`none` if it can. -/
def unsupportedReason? (caps : ClientCapabilities) (edit : WorkspaceEdit) : Option String := do
  let workspace := caps.workspace?.getD {}
  let editCaps := workspace.workspaceEdit?.getD {}
  unless workspace.applyEdit?.getD false do
    return "The editor does not support edits requested by the Lean server."
  let some changes := edit.documentChanges? | none
  unless editCaps.documentChanges?.getD false do
    return "The editor does not support this kind of edit (`documentChanges`)."
  let resourceOps := editCaps.resourceOperations?.getD #[]
  for change in changes do
    let kind? := match change with
      | .create _ => some "create" | .rename _ => some "rename" | .delete _ => some "delete"
      | .edit _ => none
    if let some kind := kind? then
      unless resourceOps.contains kind do
        return s!"The editor does not support file operations of kind `{kind}`."
  if edit.needsConfirmation && editCaps.changeAnnotationSupport?.isNone then
    return "The editor cannot ask for confirmation before applying this edit."
  none

/-- The files which `edit` creates without overwriting them, i.e. which the editor refuses to create
if they already exist. -/
def nonOverwritingCreates (edit : WorkspaceEdit) : Array DocumentUri :=
  (edit.documentChanges?.getD #[]).filterMap fun
    | .create c => if c.options?.any (fun o => o.overwrite || o.ignoreIfExists) then none else c.uri
    | _ => none

end WorkspaceEdit

/-- Serializes `p`, using `WorkspaceEdit.toJsonWithNullVersions` for `p.edit`.

TODO: remove along with `WorkspaceEdit.toJsonWithNullVersions`. -/
def ApplyWorkspaceEditParams.toJsonWithNullVersions (p : ApplyWorkspaceEditParams) : Json :=
  (toJson p).setObjVal! "edit" p.edit.toJsonWithNullVersions

end Lean.Lsp

namespace ImportGraph.Widget

/-- The files among `uris` which exist on disk. -/
def existingFiles (uris : Array Lsp.DocumentUri) : IO (Array Lsp.DocumentUri) :=
  uris.filterM fun uri => (System.Uri.fileUriToPath? uri).elim (pure false) (·.pathExists)

/-- The reason given for not applying an edit which would create the existing files `uris`. -/
def alreadyExistReason (uris : Array Lsp.DocumentUri) : String :=
  let names := uris.map fun uri =>
    s!"`{(System.Uri.fileUriToPath? uri).bind (·.fileName) |>.getD uri}`"
  s!"{", ".intercalate names.toList} already exist{if names.size == 1 then "s" else ""}."

/-- Guesses why the editor did not apply `edit`, for when the editor does not say. (VS Code never
does.) Returns `none` if there is no good guess.

* If a file which `edit` creates without overwriting now exists, the editor refused to create it.
* Otherwise, if `edit` needs confirmation, the user cancelled it.

Note that a text edit to a file whose contents have changed is not refused, since `TextDocumentEdit`s
from `Lsp.WorkspaceEdit.insertText` have no version to check: it is applied at the given position
in the changed contents. -/
def guessNotAppliedReason? (edit : Lsp.WorkspaceEdit) : IO (Option String) := do
  let existing ← existingFiles edit.nonOverwritingCreates
  if !existing.isEmpty then return alreadyExistReason existing
  if edit.needsConfirmation then return "The edit was cancelled."
  return none

/-- Asks the editor to apply `p.edit` by sending it a `workspace/applyEdit` request, and returns
the editor's response. If the editor did not apply the edit and gave no reason, fills in the reason
from `guessNotAppliedReason?` where possible.

Does not send the request, but returns `applied := false` with a reason, if

* the editor's capabilities show that it cannot apply the edit as intended, or
* the edit would create a file without overwriting it, but the file already exists. -/
@[server_rpc_method]
public def applyEditViaServer (p : Lsp.ApplyWorkspaceEditParams) :
    RequestM (RequestTask Lsp.ApplyWorkspaceEditResult) := do
  if let some reason := p.edit.unsupportedReason? (← read).initParams.capabilities then
    return ServerTask.pure <| .ok { applied := false, failureReason? := reason }
  let existing ← existingFiles p.edit.nonOverwritingCreates
  unless existing.isEmpty do
    return ServerTask.pure <| .ok { applied := false, failureReason? := alreadyExistReason existing }
  let response ← RequestM.sendServerRequest Json Lsp.ApplyWorkspaceEditResult
    "workspace/applyEdit" p.toJsonWithNullVersions
  RequestM.mapTaskCheap response fun
    | .success result => do
      if result.applied || result.failureReason?.isSome then return result
      return { result with failureReason? := ← guessNotAppliedReason? p.edit }
    | .failure _ msg =>
      return { applied := false, failureReason? := s!"The editor reported an error: {msg}" }

/--
Props for the apply-edit widget.

* `params`: the edit to apply, with an optional label for the editor's undo stack.
* `display`: the text of the clickable link.
* `notAppliedHint?`: shown if the editor does not apply the edit, and neither the editor nor
  `applyEditViaServer` can say why.
* `reveal?`: if present, a location to show in the editor once the edit has been applied.
-/
structure ApplyEditProps where
  params : Lsp.ApplyWorkspaceEditParams
  display : String
  notAppliedHint? : Option String := none
  reveal? : Option Lsp.Location := none
  deriving Server.RpcEncodable

/-- The apply-edit widget. Renders a clickable link which applies an edit via `applyEditViaServer`,
followed by the outcome once there is one. -/
@[widget_module]
def ApplyEdit : Widget.Module where javascript := r#"
import * as React from 'react'
import { EditorContext, useRpcSession } from '@leanprover/infoview'
const h = React.createElement

const defaultHint = 'The editor did not apply the edit, and did not say why.'

export default function ({ params, display, notAppliedHint, reveal }) {
  const ec = React.useContext(EditorContext)
  const rs = useRpcSession()
  // One of 'idle', 'pending', 'applied', 'notApplied', 'error'.
  const [status, setStatus] = React.useState('idle')
  const [message, setMessage] = React.useState('')

  const onClick = async () => {
    setStatus('pending')
    try {
      const result = await rs.call('ImportGraph.Widget.applyEditViaServer', params)
      if (result.applied) {
        setStatus('applied')
        if (reveal) {
          const { line, character } = reveal.range.start
          await ec.revealPosition({ uri: reveal.uri, line, character })
        }
      } else {
        setStatus('notApplied')
        setMessage(result.failureReason ?? notAppliedHint ?? defaultHint)
      }
    } catch (e) {
      console.warn('Lean widget ImportGraph.Widget.applyEditLink failed:', e)
      setStatus('error')
      setMessage('Could not apply the edit; see the developer console.')
    }
  }

  const icon = name => h('span', { className: 'codicon codicon-' + name })
  const warn = { color: 'var(--vscode-editorWarning-foreground)' }
  const err = { color: 'var(--vscode-errorForeground)' }

  // Once applied, the link is no longer clickable, so the edit cannot be applied twice.
  if (status === 'applied')
    return h('span', { title: 'Edit applied' }, icon('check'), ' ', display)
  if (status === 'pending')
    return h('span', {}, icon('loading codicon-modifier-spin'), ' ', display)

  return h('span', {},
    h('a', { onClick, className: 'link pointer dim', title: 'Apply edit' }, icon('edit'), ' ', display),
    status === 'notApplied' && h('span', { style: warn }, ' ', icon('warning'), ' ', message),
    status === 'error' && h('span', { style: err }, ' ', icon('error'), ' ', message))
}
"#

/-- Builds a `MessageData` widget which applies `edit` when clicked, and then shows whether the
editor applied it. Once applied, the widget can no longer be clicked.

* `display` is the text of the clickable link.
* `label?` labels the edit in the editor's undo stack.
* `notAppliedHint?` is shown if the editor does not apply the edit, and neither the editor nor
  `applyEditViaServer` can say why (see `guessNotAppliedReason?`).
* `reveal?` is a location to show in the editor once the edit has been applied.

See `Lsp.WorkspaceEdit.createFile`, `Lsp.WorkspaceEdit.insertText` and
`Lsp.WorkspaceEdit.requireConfirmation` for constructing edits. -/
def applyEditLink (edit : Lsp.WorkspaceEdit) (display : String) (label? : Option String := none)
    (notAppliedHint? : Option String := none) (reveal? : Option Lsp.Location := none) :
    CoreM MessageData := do
  let props : ApplyEditProps := { params := { label?, edit }, display, notAppliedHint?, reveal? }
  return .ofWidget
    (← Widget.WidgetInstance.ofHash ApplyEdit.javascriptHash <| Server.RpcEncodable.rpcEncode props)
    m!"[click-to-edit] {display}"

end ImportGraph.Widget
