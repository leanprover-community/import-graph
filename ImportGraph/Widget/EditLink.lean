/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Widget.EditLink.Check
public meta import Lean.Server.CodeActions.Basic
public meta import Lean.Widget.UserWidget

/-!
# A widget for applying a general `WorkspaceEdit`

This module provides `editLink`, which, given an `edit : WorkspaceEdit`, allows displaying a
clickable link in the infoview which applies that edit.

This includes several features:
- Semipersistent state while the elaboration snapshot in which the link was produced remains alive:
  this allows storing (and visually indicating) information such as whether the edit was
  successfully applied or not, edit dependencies for up-to-date checking, and more.
- Interactive confirmation in the infoview when the edit might be stale (e.g. if it was applied
  already)
- The ability to request confirmation in the editor diff preview, with an optionally separate button
- Automatically chosen codicons depending on the nature of the edit

and more. See `editLink` for details.
-/

open ImportGraph Lean Server

public meta section

namespace ImportGraph.Widget

/-- A location at which to reveal the user's cursor. -/
inductive RevealLocation where
  | none
    /-- The topmost location in the first edit. This is computable from the edits themselves before
    applying them, and is meaningful after applying them too. -/
  | firstEdit
    /-- A specific location to reveal in a specific file. If a nonempty range, the range is
    selected. -/
  | location (loc : Lsp.Location)
deriving Inhabited, BEq

/-- We need to show first the unsaved files to ensure they get opened in the editor at all
(otherwise the unsaved changes might be invisible; this is an issue in e.g. VS Code). Then we need
to show the location specified by `reveal`. -/
def documentsToShow (currentFile : DocumentMeta) (edit : Lsp.WorkspaceEdit)
    (unsaved : Array Lsp.DocumentUri) (reveal : RevealLocation) : Array Lsp.ShowDocumentParams :=
  let opened := unsaved.map ({ uri := · })
  let location? := match reveal with
    | .none => none
    | .firstEdit => edit.firstEditLocation?
    | .location loc => some loc
  match location? with
  | some loc => opened.push { uri := loc.uri, selection? := loc.range }
  | none => if opened.isEmpty then #[] else opened.push { uri := currentFile.uri }

inductive EditProgress where
  | idle
  | applying
  | inEditorPreview
deriving Inhabited, BEq, Repr

def EditProgress.busyReason? : EditProgress → Option String
  | .idle => none
  | .applying => "This edit is already being applied."
  | .inEditorPreview => "This edit is already being handled in the editor preview."

/-- The data backing an edit link. -/
structure EditLinkData where
  /-- A `WorkspaceEdit` with possibly extra dependence information. -/
  edit : CheckableWorkspaceEdit
  reveal : RevealLocation
  /-- The baseline state when the edit was computed, which we use for up-to-date checking. -/
  baseline? : Option Baseline
  confirmCfg : ConfirmConfig
  priorApplication : IO.Ref (Option PriorApplication)
  progress : IO.Ref EditProgress
deriving TypeName

inductive ApplyEditOutcome where
  | applied (toShow : Array Lsp.ShowDocumentParams)
  | notApplied (reason : String)
  | failed (reason : String)
  | unsupported (reason : String)
  | filesAlreadyExist (reason : String)
  | unconfirmed (reason : String)
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- What to report when the editor replied that it did not apply `edit`. Choose the
likeliest reason we can find, if any. `failureReason?` is the editor's reason. -/
def notAppliedOutcome (currentFile : DocumentMeta) (edit : Lsp.WorkspaceEdit)
    (failureReason? : Option String) : IO ApplyEditOutcome := do
  let existing ← alreadyExistingCreatedFiles edit
  unless existing.isEmpty do return .filesAlreadyExist (alreadyExistingFilesMessage existing)
  if let some reason := failureReason? then return .notApplied reason
  -- The user probably declined in the editor's preview, so there is nothing to explain.
  if edit.needsConfirmation then return .notApplied "The edit was not applied."
  -- Edits in `documentChanges?` carry the document's version, so the editor refuses them if it has
  -- changed. Those in `changes?` cannot.
  if edit.documentChanges?.isSome && edit.textEditedFiles.any (·.normEq currentFile.uri) then
    return .notApplied
      s!"{currentFile.toDisplayString} changed in the editor while the edit was being applied."
  return .notApplied "The editor did not apply the edit, and did not say why."

structure ApplyEditParams where
  /-- A persistent RPC ref backing the link, which stores the status and up-to-date info. -/
  link : WithRpcRef EditLinkData
  /-- Whether to ignore up-to-date checks. -/
  ignoreConcerns : Bool := false
  /-- Whether to confirm in the editor preview, and if so, the label to show there. -/
  confirmWithLabel? : Option String := none
deriving RpcEncodable

/-- Locks the (shared) state of `link` as appropriate for applying `edit`. If it's busy already and
can't be claimed, return `some reason`. -/
def EditLinkData.claimFor (link : EditLinkData) (edit : Lsp.WorkspaceEdit) :
    BaseIO (Option String) :=
  link.progress.modifyGet fun
    | .idle => (none, if edit.needsConfirmation then .inEditorPreview else .applying)
    | current => (current.busyReason?, current)

@[server_rpc_method]
public def applyEditViaServer (p : ApplyEditParams) : RequestM (RequestTask ApplyEditOutcome) := do
  let link := p.link.val
  let currentFile := (← RequestM.readDoc).meta
  let caps := (← read).initParams.capabilities
  let edit : CheckableWorkspaceEdit := match p.confirmWithLabel? with
    | none => link.edit
    | some label =>
      let marked := link.edit.requireConfirmation label
      -- If the editor cannot ask the user to confirm the edit, it is applied without asking:
      -- applying it is more useful than holding to the wish to confirm it.
      if (marked.confirmationUnsupportedReason? caps).isNone then
        { link.edit with toWorkspaceEdit := marked }
      else link.edit
  match ← edit.precheck caps currentFile link.baseline? (← link.priorApplication.get)
      (needsApplyEdit := true) with
  | .unsupported reason => return ServerTask.pure <| .ok (.unsupported reason)
  | .filesAlreadyExist files =>
    return ServerTask.pure <| .ok (.filesAlreadyExist (alreadyExistingFilesMessage files))
  | .concerns found =>
    unless p.ignoreConcerns do
      let toConfirm := found.filter link.confirmCfg
      -- The editor's own confirmation, if it asks for one, shows the rest.
      let editorAsks := edit.needsConfirmation && (edit.confirmationUnsupportedReason? caps).isNone
      let toConfirm := if editorAsks then toConfirm.notShownInPreview edit else toConfirm
      unless toConfirm.isEmpty do
        return ServerTask.pure <| .ok (.unconfirmed toConfirm.message)
    -- Attach the version of the document we just checked, so that the editor
    -- refuses the edits to it if the document changes before the edits are applied.
    let edit := edit.fillMissingVersionsFor currentFile
    -- Determine which files are left unsaved
    let others := edit.textEditedFiles.filter (!·.normEq currentFile.uri)
    let before ← DiskRecord.record <| others.foldl (init := ∅) (·.insert · #[.whole])
    let params : Lsp.ApplyWorkspaceEditParams := { edit }
    -- Claim the link until the editor replies, so that the edit is not sent twice at once.
    if let some reason ← link.claimFor edit then
      return ServerTask.pure <| .ok (.notApplied reason)
    let release : BaseIO Unit := link.progress.set .idle
    let response ← try
        -- TODO: remove `_toJsonWithNullVersions` (and send `params`) when lean4#17154 lands
        RequestM.sendServerRequest Json Lsp.ApplyWorkspaceEditResult
          "workspace/applyEdit" params._toJsonWithNullVersions
      catch e => release; throw e
    RequestM.mapTaskCheap response fun response => do
      release
      match response with
      | .success result =>
        if result.applied then
          link.priorApplication.set (some .appliedFromLink)
          let unsaved ← before.filesNotReceivingText
          return .applied <| documentsToShow currentFile edit unsaved link.reveal
        notAppliedOutcome currentFile edit result.failureReason?
      | .failure .parseError msg => return .failed s!"The editor's reply could not be read: {msg}"
      | .failure _ msg => return .failed s!"The editor reported an error: {msg}"

def PriorApplication.hoverText : PriorApplication → String
  | .appliedFromLink => "Edit applied"
  | .requestedAsCodeAction => "Edit requested as code action"

@[server_rpc_method]
public def priorApplicationHoverText (link : WithRpcRef EditLinkData) :
    RequestM (RequestTask (Option String)) := do
  return ServerTask.pure <| .ok ((← link.val.priorApplication.get).map (·.hoverText))

/-- A code action which offers the edit provided by an edit link (see `editLink`). -/
structure EditCodeAction where
  /-- The syntax at which the code action is offered. Like the try-this code action, we only look
  at the line(s) of `ref` when deciding whether to offer the code action and offer them on the
  whole line, ignoring the character information. -/
  ref : Syntax
  /-- The title of the code action that appears in the dropdown menu. (If the edit is being
  confirmed in the editor preview, it also acts as the `label` there.) -/
  title : String
deriving Inhabited, BEq, Repr

/-- The infotree entry for an `EditCodeAction` searched for by the code action handler. -/
structure EditCodeActionInfo where
  /-- The backend of the link whose edit is offered by this code action. This enables the code
  action to communicate back to the link that it has been applied. -/
  link : EditLinkData
  /-- The title of the code action that appears in the dropdown menu. See `EditCodeAction.title`. -/
  title : String
deriving TypeName

/-- The edit from the backend of an edit link as a code action edit. May return a reason it cannot be applied as an error.

If the edit is being applied a second time, or what it depends on has changed, confirms in the editor
diff preview. -/
def EditLinkData.codeActionEdit (caps : Lsp.ClientCapabilities) (currentFile : DocumentMeta)
    (link : EditLinkData) (confirmationLabel : String) : IO (Except String Lsp.WorkspaceEdit) := do
  let versioned (edit : Lsp.WorkspaceEdit) := edit.fillMissingVersionsFor currentFile
  -- TODO: remove this refusal when lean4#17154 lands
  -- `changes?` is copied since `requireConfirmation` would do so.
  if (versioned
      link.edit.toWorkspaceEdit.copyChangesToDocumentChanges)._hasUnversionedTextEdits then
    return .error "This edit cannot currently be applied as a code action, since it changes the \
      text of files other than the current document. This limitation will be lifted soon."
  if let some reason := (← link.progress.get).busyReason? then return .error reason
  match ← link.edit.precheck caps currentFile link.baseline? (← link.priorApplication.get)
      (needsApplyEdit := false) with
  | .unsupported reason => return .error reason
  | .filesAlreadyExist files => return .error (alreadyExistingFilesMessage files)
  | .concerns found =>
    let toConfirm := found.filter link.confirmCfg
    if toConfirm.isEmpty then return .ok (versioned link.edit.toWorkspaceEdit)
    let reason := toConfirm.message
    -- Confirm in the editor preview if there is a reason to be concerned.
    -- Note: this may just apply the edit without asking if an editor does not support confirming,
    -- but we take that to be more useful than erroring.
    return .ok (versioned (link.edit.requireConfirmation confirmationLabel reason))

/-- Offers a code action recorded in the infotrees from (the backend of) an edit link.

When one is chosen, the associated link records that its code action was chosen (see
`PriorApplication.requestedAsCodeAction`). If it fails or is refused by the precheck, the editor is
asked to show why, with a `window/showMessageRequest` request. (We don't wait for a response, so
this does not block anything.) -/
@[code_action_provider]
def editLinkCodeActions : CodeActionProvider := fun params snap => do
  let rc ← read
  let currentFile := rc.doc.meta
  let caps := rc.initParams.capabilities
  let infos := snap.infoTree.foldInfo (init := #[]) fun _ info infos => Id.run do
    let .ofCustomInfo { stx, value } := info | infos
    let some codeAction := value.get? EditCodeActionInfo | infos
    let some range := stx.getRange? | infos
    let range := currentFile.text.utf8RangeToLspRange range
    let overlaps :=
      range.start.line ≤ params.range.end.line && params.range.start.line ≤ range.end.line
    unless overlaps do return infos
    infos.push codeAction
  return infos.map fun { link, title } => {
    eager := { title, kind? := "quickfix" }
    lazy? := some do
      match ← link.codeActionEdit caps currentFile title with
      | .ok edit =>
        link.priorApplication.set (some .requestedAsCodeAction)
        return { title, kind? := "quickfix", edit? := edit }
      | .error reason =>
        let message : Lsp.ShowMessageRequestParams :=
          { type := .warning, message := reason, actions? := none }
        let request := RequestM.sendServerRequest Lsp.ShowMessageRequestParams Json
          "window/showMessageRequest" message
        discard <| EIO.toIO (fun e => .userError e.message) (request.run rc)
        return { title, kind? := "quickfix" } }

/-- Which side of the base link to display on. -/
inductive EditLinkDisplay.Side where
  | /-- Display before the base link. -/ before
  | /-- Display after the base link. -/ after
deriving Inhabited, BEq, Repr, ToJson, FromJson

-- TODO: merge with `Copy` widget version
inductive EditLinkDisplay.Content where
  | text (text : String) (hasIcon := true)
  | iconOnly
deriving Inhabited, BEq, Repr, ToJson, FromJson

namespace EditLinkDisplay.Content

instance : Coe String EditLinkDisplay.Content where
  coe s := .text s

def text? : EditLinkDisplay.Content → Option String
  | .text s _ => s
  | .iconOnly => none

end EditLinkDisplay.Content

/--
How to render a clickable button (by default an icon, but possibly text) allowing the user to
confirm the edit in an editor diff preview.
-/
structure EditLinkDisplay.ConfirmInEditorDisplay where
  /-- Which side of the base link to locate the confirm-in-editor link. -/
  side : EditLinkDisplay.Side := .before
  /-- How to display the button. -/
  content : EditLinkDisplay.Content := .iconOnly
  /-- The codicon name for the icon. -/
  icon : String := "surround-with"
  hoverText : String := "Review and apply in editor preview"
  -- The label of the edit in the editor preview. If `none`, the text of the base link, or else its
  -- hover text.
  editorLabel? : Option String := none
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- The visible clickable text and/or icon constituting the link in the infoview. -/
structure EditLinkDisplay where
  content : EditLinkDisplay.Content
  /-- If `none`, the icon is automatically determined from the nature of the edit. This is ignored
  if `content := .text _ (hasIcon := false)`. -/
  iconOverride? : Option String := none
  hoverText := "Apply edit"
  /-- Whether to render an additional link alongside the base link which, if clicked, allows the
  user to confirm the diff in an editor preview. By default, `none` (i.e. not shown); `some {}`
  shows just a codicon similar to `[⋯]` before the link.

  Note that this is ignored when the edit itself must be confirmed.

  To create a standalone link, instead construct an ordinary link via
  `editLink (edit.requireConfirmation ...)` with `confirmInEditorDisplay? := none` (the default). -/
  confirmInEditorDisplay? : Option EditLinkDisplay.ConfirmInEditorDisplay := none
deriving Inhabited, BEq, Repr, ToJson, FromJson

namespace EditLinkDisplay

instance : Coe Content EditLinkDisplay where
  coe content := { content }

instance : Coe String EditLinkDisplay where
  coe s := { content := .text s }

abbrev text (s : String) (hasIcon := true) : EditLinkDisplay :=
  { content := .text s hasIcon }

abbrev iconOnly : EditLinkDisplay :=
  { content := .iconOnly }

abbrev confirming (content : Content) : EditLinkDisplay :=
  { content, confirmInEditorDisplay? := some {} }

def text? (display : EditLinkDisplay) : Option String :=
  display.content.text?

end EditLinkDisplay

structure EditLinkProps where
  link : WithRpcRef EditLinkData
  display : EditLinkDisplay
  /-- The default codicon shown if `display` does not override it. -/
  defaultIcon : String
  editAsksEditor : Bool
deriving Server.RpcEncodable

@[widget_module]
def EditLink : Widget.Module where javascript := r#"
import * as React from 'react'
import { EditorContext, useRpcSession } from '@leanprover/infoview'
const h = React.createElement

const warn = 'var(--vscode-editorWarning-foreground)'
const err = 'var(--vscode-errorForeground)'
const spinner = 'loading codicon-modifier-spin'

export default function ({ link, display, defaultIcon, editAsksEditor }) {
  // How the link looks in each kind of state.
  const looks = {
    idle:        { iconName: display.iconOverride ?? defaultIcon, title: display.hoverText },
    pending:     { iconName: spinner, title: 'Applying edit...' },
    inEditorPreview: { iconName: spinner, title: 'Edit is being handled in the editor preview...' },
    applied:     { iconName: 'check', title: 'Edit applied' },
    unconfirmed: { iconName: 'question', title: 'Apply this edit anyway?', color: warn },
    notApplied:  { iconName: 'warning',
      title: 'Edit not applied; click to try again', color: warn },
    filesAlreadyExist: { iconName: 'warning',
      title: 'Edit not applied: it would create files which already exist', color: warn },
    failed:      { iconName: 'error',
      title: 'Edit not applied: the editor reported an error', color: err },
    unsupported: { iconName: 'error',
      title: 'Edit not applied: the editor does not support it', color: err },
    error:       { iconName: 'error',
      title: 'Request to the Lean server failed; see the developer console', color: err },
  }
  const ec = React.useContext(EditorContext)
  const rs = useRpcSession()
  // The link's state: `{ kind }`, where `kind` is a key of `looks`. Mostly an outcome of
  // `applyEditViaServer` along with its arguments, such as the `reason` for not applying the edit.
  // Then it also has the `confirmWithLabel` the server was called with, so that applying the edit
  // anyway does the same.
  const [state, setState] = React.useState({ kind: 'idle' })
  // The latest 'applied' state, which declining to confirm returns to.
  const lastApplied = React.useRef(null)
  const settled = () => lastApplied.current ?? { kind: 'idle' }

  // When mounted, asks the server whether the edit has been applied already, from this or another
  // widget showing the link, or as a code action, and if so, what to say on hover. Changes nothing
  // if the user has clicked in the meantime.
  React.useEffect(() => {
    let mounted = true
    rs.call('ImportGraph.Widget.priorApplicationHoverText', link)
      .then(title => {
        if (!mounted || title == null) return
        const appliedState = { kind: 'applied', title }
        lastApplied.current ??= appliedState
        setState(current => current.kind === 'idle' ? appliedState : current)
      })
      .catch(e => console.warn('Lean widget ImportGraph.Widget.editLink failed to get status:', e))
    return () => { mounted = false }
  }, [rs, link])

  // `confirmWithLabel` is the label of the edit in the editor's preview, or null not to ask there.
  const apply = async (ignoreConcerns, confirmWithLabel) => {
    // If the editor asks the user to confirm the edit, in its preview, it may leave the edit there
    // for as long as the user takes, so the wait is shown as that.
    setState({ kind: confirmWithLabel != null || editAsksEditor ? 'inEditorPreview' : 'pending' })
    let outcome
    try {
      outcome = await rs.call('ImportGraph.Widget.applyEditViaServer',
        { link, ignoreConcerns, confirmWithLabel })
    } catch (e) {
      console.warn('Lean widget ImportGraph.Widget.editLink failed:', e)
      setState({ kind: 'error', reason: 'Could not apply the edit; see the developer console.' })
      return
    }
    // The derived JSON of an `ApplyEditOutcome` is its constructor's name if it has no arguments,
    // and otherwise `{ [name]: { ...arguments } }`. The state is `{ kind: name, ...arguments }`.
    const [kind, args] = typeof outcome === 'string' ? [outcome, {}] : Object.entries(outcome)[0]
    outcome = { kind, ...args }
    if (outcome.kind === 'applied') {
      lastApplied.current = { kind: 'applied' }
      setState(lastApplied.current)
      for (const show of outcome.toShow) await ec.api.showDocument(show)
    } else setState({ ...outcome, confirmWithLabel })
  }

  const { iconName, color } = looks[state.kind]
  const title = state.title ?? looks[state.kind].title
  const codicon = name => 'font-codicon codicon codicon-' + name
  // The color of a warning or an error for the leading codicon or warning/error messages shown.
  const tone = color ? { color } : undefined
  // A part of the link. While the edit is being applied, or handled in the editor preview, no part
  // can be clicked. Otherwise, clicking applies the edit; the link stays clickable once applied,
  // since the server may then ask for confirmation to apply it again, depending on the config.
  const busy = state.kind === 'pending' || state.kind === 'inEditorPreview'
  const part = (confirmWithLabel, partTitle, className, style, ...children) => busy
    ? h('span', { title, className, style }, ...children)
    : h('a', { onClick: () => void apply(false, confirmWithLabel), title: partTitle,
        className: 'link pointer dim ' + className, style }, ...children)

  // A margin of `width` on one side of a codicon, which sets it off from what is next to it: 0.4em
  // between a codicon and its text, and 0.2em beside a confirm-in-editor link which is only a
  // codicon. (One with text is set off by 0.4em too.)
  const gap = (side, width) => side === 'after' ? { marginRight: width } : { marginLeft: width }
  // Icon-only: the codicon is the content. Otherwise, its text is preceded by the codicon if
  // asked for, or if there is a state to show.
  const { content, confirmInEditorDisplay: confirmDisplay } = display
  const showIcon = content === 'iconOnly' || content.text.hasIcon || state.kind !== 'idle'
  const contentPart = content === 'iconOnly'
    ? part(null, title, codicon(iconName), tone)
    : part(null, title, '', undefined,
        showIcon &&
          h('span', { className: codicon(iconName), style: { ...tone, ...gap('after', '0.4em') } }),
        content.text.text)
  // The confirm-in-editor link is laid out like the content, but does not show the state.
  const confirmGap = width => gap(confirmDisplay.side === 'before' ? 'after' : 'before', width)
  const editorLabel = confirmDisplay?.editorLabel ?? content.text?.text ?? display.hoverText
  const confirmPart = confirmDisplay && (confirmDisplay.content === 'iconOnly'
    ? part(editorLabel, confirmDisplay.hoverText, codicon(confirmDisplay.icon), confirmGap('0.2em'))
    : part(editorLabel, confirmDisplay.hoverText, '', confirmGap('0.4em'),
        confirmDisplay.content.text.hasIcon &&
          h('span', { className: codicon(confirmDisplay.icon), style: gap('after', '0.4em') }),
        confirmDisplay.content.text.text))
  const parts = !confirmDisplay ? [contentPart]
    : confirmDisplay.side === 'before' ? [confirmPart, contentPart] : [contentPart, confirmPart]

  const action = (text, title, onClick) =>
    h('a', { onClick, title, className: 'link pointer dim' }, text)
  // The response shown below the link in some kinds of state: how severe it is, which it begins
  // with, its ARIA role, and links after the reason.
  const response = {
    unconfirmed: () => ({ severity: 'warning', role: 'status', actions: [
      action('[apply anyway]', 'Apply the edit anyway',
        () => void apply(true, state.confirmWithLabel)),
      action('[cancel]', 'Do not apply the edit', () => setState(settled()))] }),
    notApplied: () => ({ severity: 'warning', role: 'status', actions: [] }),
    filesAlreadyExist: () => ({ severity: 'warning', role: 'status', actions: [] }),
    failed: () => ({ severity: 'error', role: 'alert', actions: [] }),
    unsupported: () => ({ severity: 'error', role: 'alert', actions: [] }),
    error: () => ({ severity: 'error', role: 'alert', actions: [] }),
  }[state.kind]?.()
  // Put the response on its own line after the widget. (A block would end its line too, so
  // that a newline after the widget in its message would leave an empty line.)
  // Its links, if any, follow on their own line too.
  const responseLine = response && h('span', { role: response.role },
    h('span', { style: tone }, `${response.severity}: ${state.reason}`),
    ...(response.actions.length > 0
      ? [h('br'), ...response.actions.flatMap((a, i) => i > 0 ? [' ', a] : [a])] : []))
  return h('span', {}, ...parts, response && h('br'), responseLine)
}
"#

/-- Create a new backend for an edit link. This manages semipersistent state, like whether the edit
was applied already. See `editLink` for details. -/
def EditLinkData.new {m : Type → Type} [Monad m] [MonadLiftT IO m] [MonadLog m]
    (edit : Lsp.WorkspaceEdit) (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]) : m EditLinkData := do
  let edit : CheckableWorkspaceEdit := { toWorkspaceEdit := edit, extraDependencies }
  let baseline? ← if confirmCfg.ifDependenciesChanged then
    let currentFileUri ← Lsp.DocumentUri.approxOfFileName (← getFileName)
    some <$> Baseline.record currentFileUri (← getFileMap) edit
  else pure none
  let priorApplication ← (IO.mkRef none : IO _)
  let progress ← (IO.mkRef .idle : IO _)
  return { edit, reveal, baseline?, confirmCfg, priorApplication, progress }

def EditLinkData.pushCodeAction {m : Type → Type} [Monad m] [Elab.MonadInfoTree m]
    (link : EditLinkData) (ref : Syntax) (title : String) : m Unit := do
  let info : EditCodeActionInfo := { link, title }
  Elab.pushInfoLeaf <| .ofCustomInfo { stx := ref, value := .mk info }

/-- Create a widget backed by a `link : EditLinkData`, which manages semipersistent state.
`display` determines the visual content of the link. See `editLink` for more. -/
def EditLinkData.widget (link : EditLinkData) (display : EditLinkDisplay) : CoreM MessageData := do
  let defaultIcon := link.edit.codicon?.getD "edit-sparkle"
  let editAsksEditor := link.edit.needsConfirmation
  -- If the link itself requires confirmation, don't add a separate link.
  let display :=
    if editAsksEditor then { display with confirmInEditorDisplay? := none } else display
  let props : EditLinkProps := {
    link := ← WithRpcRef.mk link, display, defaultIcon, editAsksEditor }
  let mut msg := m!"[apply]{if let some text := display.text? then m!" {text}" else m!""}"
  if let some { side, content .. } := display.confirmInEditorDisplay? then
    let confirmMsg := m!"[review]{if let some text := content.text? then m!" {text}" else m!""}"
    match side with
    | .before => msg := m!"{confirmMsg} {msg}"
    | .after  => msg := m!"{msg} {confirmMsg}"
  return .ofWidget
    (← Widget.WidgetInstance.ofHash EditLink.javascriptHash <|
      Server.RpcEncodable.rpcEncode props)
    msg

/--
Creates a clickable widget that applies the `edit : Lsp.WorkspaceEdit` when clicked, or else offers
interactive feedback for why it couldn't be applied.

`display : EditLinkDisplay` specifies the visible clickable link text. A `String` may be used
directly here (and will be coerced to an `EditLinkDisplay`), in which case the link text is that
string plus an icon determined from how the edit modifies file.

Using the preset `.confirming s`, where `s` may be given as a `String`, prepends a clickable icon
allowing confirmation in the editor diff preview (assuming it's supported).

The icons, hover text, and more are configurable; see `EditLinkDisplay` for more configuration
options.

### Optional arguments:

* `reveal : RevealLocation := .firstEdit`: where to put the cursor once the edit is applied. By
  default, it is put at the top of the first edit in `edit`. It may instead be `.none` or a
  `.location loc`, where `loc` is an arbitrary `Lsp.Location`. (If it specifies a nonempty range,
  that text will be selected.)
* `confirmCfg : ConfirmConfig := {}`: determines under what circumstances the widget interactively
  confirms *in the infoview* when the edit may be out-of-date, e.g. if it was already applied. By
  default, it asks for confirmation when it detects staleness. (This is unrelated to confirming the
  edit in the editor's diff preview.)
-/
def editLink (edit : Lsp.WorkspaceEdit) (display : EditLinkDisplay)
    (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[])
    (codeAction? : Option EditCodeAction := none) : CoreM MessageData := do
  let link ← EditLinkData.new edit reveal confirmCfg extraDependencies
  if let some { ref, title } := codeAction? then link.pushCodeAction ref title
  link.widget display

/-- Offers `edit` exclusively as a code action (without a clickable link).

To retain the link backend created, use `link ← EditLinkData.new ..` followed by
`link.pushCodeAction ..` instead. -/
def pushEditCodeAction {m : Type → Type} [Monad m] [MonadLiftT IO m] [MonadLog m]
    [Elab.MonadInfoTree m] (edit : Lsp.WorkspaceEdit) (ref : Syntax) (title : String)
    (reveal : RevealLocation := .firstEdit) (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]) : m Unit := do
  let link ← EditLinkData.new edit reveal confirmCfg extraDependencies
  link.pushCodeAction ref title

end ImportGraph.Widget
