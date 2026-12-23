/-
Copyright (c) 2026 Thomas R. Murrills. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Thomas R. Murrills
-/
module

public meta import ImportGraph.Util.Deferred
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

inductive EditSource where
  | eager (edit : CheckableWorkspaceEdit)
  /-- An edit computed when it is needed, by `edit`. If `precomputed?` is given, it is `edit`'s
  result when the link was made, which is used instead while the files it depends on are as they
  were. -/
  | lazy (edit : Deferred CheckableWorkspaceEdit) (precomputed? : Option CheckableWorkspaceEdit)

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
  source : EditSource
  reveal : RevealLocation
  /-- The baseline state when the edit was computed, which we use for up-to-date checking. -/
  baseline? : Option Baseline
  confirmCfg : ConfirmConfig
  cancellation : CallCancellation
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
  /-- The edit was not sent to the editor, since the user cancelled it first. -/
  | cancelled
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

def unlessCancelled (cancelTk : IO.CancelToken) (k : RequestM (RequestTask ApplyEditOutcome)) :
    RequestM (RequestTask ApplyEditOutcome) := do
  if ← cancelTk.isSet then return ServerTask.pure <| .ok .cancelled
  k

/-- Whether `p` shows that the files have changed since an edit was computed, so that it should be
computed again: what it depends on has changed, or files it would create now exist. -/
def Precheck.stale : Precheck → Bool
  | .filesAlreadyExist _ => true
  | .concerns found => !found.dependencyChanges.isEmpty
  | .unsupported _ => false

/-- Locks the (shared) state of `link` as appropriate for applying `edit`. If it's busy already and
can't be claimed, return `some reason`. -/
def EditLinkData.claimFor (link : EditLinkData) (edit : Lsp.WorkspaceEdit) :
    BaseIO (Option String) :=
  link.progress.modifyGet fun
    | .idle => (none, if edit.needsConfirmation then .inEditorPreview else .applying)
    | current => (current.busyReason?, current)

def checkAndApply (link : EditLinkData) (edit : CheckableWorkspaceEdit)
    (baseline? : Option Baseline) (ignoreConcerns : Bool) (confirmWithLabel? : Option String)
    (cancelTk : IO.CancelToken) :
    RequestM (RequestTask ApplyEditOutcome) := do
  let currentFile := (← RequestM.readDoc).meta
  let caps := (← read).initParams.capabilities
  let edit : CheckableWorkspaceEdit := match confirmWithLabel? with
    | none => edit
    | some label =>
      let marked := edit.requireConfirmation label
      -- If the editor cannot ask the user to confirm the edit, it is applied without asking:
      -- applying it is more useful than holding to the wish to confirm it.
      if (marked.confirmationUnsupportedReason? caps).isNone then
        { edit with toWorkspaceEdit := marked }
      else edit
  match ← edit.precheck caps currentFile baseline? (← link.priorApplication.get)
      (needsApplyEdit := true) with
  | .unsupported reason => return ServerTask.pure <| .ok (.unsupported reason)
  | .filesAlreadyExist files =>
    return ServerTask.pure <| .ok (.filesAlreadyExist (alreadyExistingFilesMessage files))
  | .concerns found =>
    unless ignoreConcerns do
      let toConfirm := found.filter link.confirmCfg
      -- The editor's own confirmation, if it asks for one, shows the rest.
      let editorAsks := edit.needsConfirmation && (edit.confirmationUnsupportedReason? caps).isNone
      let toConfirm := if editorAsks then toConfirm.notShownInPreview edit else toConfirm
      unless toConfirm.isEmpty do
        return ServerTask.pure <| .ok (.unconfirmed toConfirm.message)
    unlessCancelled cancelTk do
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

structure ApplyEditParams where
  /-- A persistent RPC ref backing the link, which stores the status and up-to-date info. -/
  link : WithRpcRef EditLinkData
  /-- Whether to ignore up-to-date checks. -/
  ignoreConcerns : Bool := false
  /-- Whether to confirm in the editor preview, and if so, the label to show there. -/
  confirmWithLabel? : Option String := none
  callId : String
deriving RpcEncodable

@[server_rpc_method]
public def applyEditViaServer (p : ApplyEditParams) : RequestM (RequestTask ApplyEditOutcome) := do
  let link := p.link.val
  let cancelTk ← link.cancellation.token p.callId
  let outcome ← unlessCancelled cancelTk do
    match link.source with
    | .eager edit =>
      checkAndApply link edit link.baseline? p.ignoreConcerns p.confirmWithLabel? cancelTk
    | .lazy lazy precomputed? =>
      let currentFile := (← RequestM.readDoc).meta
      if let some edit := precomputed? then
        let caps := (← read).initParams.capabilities
        let checked ← edit.precheck caps currentFile link.baseline? (← link.priorApplication.get)
          (needsApplyEdit := true)
        unless checked.stale do
          return ←
            checkAndApply link edit link.baseline? p.ignoreConcerns p.confirmWithLabel? cancelTk
      -- The edit is computed from the files as they are now, the current document included, and
      -- `checkAndApply` attaches the document's version to it, so it needs no baseline.
      let computed ← RequestM.asTask (lazy.run cancelTk (some currentFile.text) : IO _)
      RequestM.bindRequestTaskCheap computed fun result => unlessCancelled cancelTk do
        match result with
        | .ok edit => checkAndApply link edit none p.ignoreConcerns p.confirmWithLabel? cancelTk
        | .error msg =>
          let msg ← msg.toString
          return ServerTask.pure <| .ok (.failed s!"Could not compute the edit: {msg}")
  RequestM.mapTaskCheap outcome fun result => do
    link.cancellation.finish p.callId
    match result with
    | .ok outcome => return outcome
    | .error e => throw e

structure CancelEditParams where
  link : WithRpcRef EditLinkData
  callId : String
deriving RpcEncodable

@[server_rpc_method]
public def cancelEditViaServer (p : CancelEditParams) : RequestM (RequestTask Bool) := do
  p.link.val.cancellation.cancel p.callId
  return ServerTask.pure <| .ok true

def PriorApplication.hoverText : PriorApplication → String
  | .appliedFromLink => "Edit applied"
  | .requestedAsCodeAction => "Edit requested as code action"

@[server_rpc_method]
public def priorApplicationHoverText (link : WithRpcRef EditLinkData) :
    RequestM (RequestTask (Option String)) := do
  return ServerTask.pure <| .ok ((← link.val.priorApplication.get).map (·.hoverText))

/-- A code action which offers an edit link's edit, besides the link itself (see `editLink`). -/
structure EditCodeAction where
  /-- The syntax at which the code action is offered: whenever the cursor or selection is on one of
  its lines. -/
  ref : Syntax
  /-- The title of the code action. -/
  title : String
deriving Inhabited, BEq, Repr

/-- The info tree entry for an `EditCodeAction`, which `editLinkCodeActions` looks for. -/
structure EditCodeActionInfo where
  /-- The link whose edit the code action offers. -/
  link : EditLinkData
  /-- The title of the code action. -/
  title : String
deriving TypeName

/-- The edit which the code action of `link` gives the editor to apply from `currentFile` when the
user chooses it, or why it gives none.

It gives none while something is under way with the edit from the link (see
`EditLinkData.progress`). Otherwise, a lazy edit is computed first, without a way to cancel it. The
edit is then checked with `precheck`, as when the link is clicked. If it needs confirmation, it is
marked with `Lsp.WorkspaceEdit.requireConfirmation`, so that the editor asks the user to confirm it,
with `confirmationLabel` as its label and the reason as its description; an editor which cannot ask
applies it without asking. It is refused if it changes the text of files other than `currentFile`
(see `Lsp.WorkspaceEdit._hasUnversionedTextEdits`). -/
def codeActionEdit (caps : Lsp.ClientCapabilities) (currentFile : DocumentMeta)
    (link : EditLinkData) (confirmationLabel : String) : IO (Except String Lsp.WorkspaceEdit) := do
  if let some reason := (← link.progress.get).busyReason? then return .error reason
  match link.source with
  | .eager edit => check edit link.baseline?
  | .lazy lazy precomputed? =>
    if let some edit := precomputed? then
      let checked ← edit.precheck caps currentFile link.baseline? (← link.priorApplication.get)
        (needsApplyEdit := false)
      unless checked.stale do
        return ← check edit link.baseline?
    match ← lazy.run (← IO.CancelToken.new) (some currentFile.text) with
    | .ok edit => check edit none
    | .error msg => return .error s!"Could not compute the edit: {← msg.toString}"
where
  /-- Checks the edit `edit` of `link` against `baseline?`, as above. -/
  check (edit : CheckableWorkspaceEdit) (baseline? : Option Baseline) :
      IO (Except String Lsp.WorkspaceEdit) := do
    let versioned (edit : Lsp.WorkspaceEdit) := edit.fillMissingVersionsFor currentFile
    -- TODO: remove this refusal (and its mention in the docstring) when lean4#17154 lands
    -- `changes?` is copied since `requireConfirmation` would do so.
    if (versioned edit.toWorkspaceEdit.copyChangesToDocumentChanges)._hasUnversionedTextEdits then
      return .error "This edit cannot be applied as a code action, since it changes the text of \
        files other than the current document; click its link instead."
    match ← edit.precheck caps currentFile baseline? (← link.priorApplication.get)
        (needsApplyEdit := false) with
    | .unsupported reason => return .error reason
    | .filesAlreadyExist files => return .error (alreadyExistingFilesMessage files)
    | .concerns found =>
      let toConfirm := found.filter link.confirmCfg
      if toConfirm.isEmpty then return .ok (versioned edit.toWorkspaceEdit)
      let reason := toConfirm.message
      -- If the editor cannot ask the user to confirm the edit, it applies it without asking.
      return .ok (versioned (edit.requireConfirmation confirmationLabel reason))

/-- Offers the code actions of the edit links whose syntax (see `EditCodeAction.ref`) is on the
lines of `params.range`.

When one is chosen, `codeActionEdit` gives its edit, and the link records that its code action was
chosen (see `PriorApplication.requestedAsCodeAction`). If it gives none, the editor is asked to show
why, with a `window/showMessageRequest` request whose response is not awaited. Lean computes the
code actions again when one is chosen (see `Lean.Server.handleCodeActionResolve`), so the document
is then as it is at that moment. -/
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
      match ← codeActionEdit caps currentFile link title with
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
  lazy : Bool
deriving Server.RpcEncodable

@[widget_module]
def EditLink : Widget.Module where javascript := r#"
import * as React from 'react'
import { EditorContext, useRpcSession } from '@leanprover/infoview'
const h = React.createElement

const warn = 'var(--vscode-editorWarning-foreground)'
const err = 'var(--vscode-errorForeground)'
const spinner = 'loading codicon-modifier-spin'

// A random ID for a call to `applyEditViaServer`. It must differ from the IDs of other calls on the
// same link, which other widgets showing the link may make too, so it cannot merely count.
const newCallId = () =>
  Array.from(crypto.getRandomValues(new Uint32Array(4)), n => n.toString(16).padStart(8, '0'))
    .join('')

export default function ({ link, display, defaultIcon, editAsksEditor, lazy }) {
  // How the link looks in each kind of state.
  const looks = {
    idle:        { iconName: display.iconOverride ?? defaultIcon, title: display.hoverText },
    pending:     { iconName: spinner, title: 'Applying edit...' },
    cancelling:  { iconName: spinner, title: 'Cancelling...' },
    inEditorPreview: { iconName: spinner, title: 'Edit is being handled in the editor preview...' },
    applied:     { iconName: 'check', title: 'Edit applied' },
    unconfirmed: { iconName: 'question', title: 'Apply this edit anyway?', color: warn },
    notApplied:  { iconName: 'warning',
      title: 'Edit not applied; click to try again', color: warn },
    filesAlreadyExist: { iconName: 'warning',
      title: 'Edit not applied: it would create files which already exist', color: warn },
    failed:      { iconName: 'error',
      title: 'Edit not applied: an error occurred', color: err },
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
  // The latest 'applied' state, which cancelling returns to.
  const lastApplied = React.useRef(null)
  const settled = () => lastApplied.current ?? { kind: 'idle' }
  // The ID of the call to `applyEditViaServer` being waited for, if any. The outcomes of other
  // calls, which the user stopped waiting for, are ignored.
  const callId = React.useRef(null)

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
    const id = newCallId()
    callId.current = id
    // If the editor asks the user to confirm the edit, in its preview, it may leave the edit there
    // for as long as the user takes, so the wait is shown as that. A lazy edit is computed first,
    // which can be cancelled, and the widget cannot tell when it is sent, so its wait is shown as
    // pending throughout.
    const asksEditor = confirmWithLabel != null || editAsksEditor
    setState({ kind: !lazy && asksEditor ? 'inEditorPreview' : 'pending' })
    let outcome
    try {
      outcome = await rs.call('ImportGraph.Widget.applyEditViaServer',
        { link, ignoreConcerns, confirmWithLabel, callId: id })
    } catch (e) {
      if (id !== callId.current) return
      callId.current = null
      console.warn('Lean widget ImportGraph.Widget.editLink failed:', e)
      setState({ kind: 'error', reason: 'Could not apply the edit; see the developer console.' })
      return
    }
    if (id !== callId.current) return
    callId.current = null
    // The derived JSON of an `ApplyEditOutcome` is its constructor's name if it has no arguments,
    // and otherwise `{ [name]: { ...arguments } }`. The state is `{ kind: name, ...arguments }`.
    const [kind, args] = typeof outcome === 'string' ? [outcome, {}] : Object.entries(outcome)[0]
    outcome = { kind, ...args }
    if (outcome.kind === 'applied') {
      lastApplied.current = { kind: 'applied' }
      setState(lastApplied.current)
      for (const show of outcome.toShow) await ec.api.showDocument(show)
    } else if (outcome.kind === 'cancelled') {
      setState(settled())
    } else setState({ ...outcome, confirmWithLabel })
  }

  // Asks the server to cancel the call being waited for, and keeps waiting for its outcome: if the
  // edit had already been sent to the editor, the outcome says what the editor did with it.
  const cancel = () => {
    setState({ kind: 'cancelling' })
    rs.call('ImportGraph.Widget.cancelEditViaServer', { link, callId: callId.current })
      .catch(e => console.warn('Lean widget ImportGraph.Widget.editLink failed to cancel:', e))
  }

  // Stops waiting for the call, e.g. if it is computing an edit which cannot be interrupted.
  const stopWaiting = () => {
    callId.current = null
    setState(settled())
  }

  // The kind of state, once it has lasted long enough to show its controls. Most edits are applied
  // or cancelled at once, and the controls would only flash.
  const [lingeringKind, setLingeringKind] = React.useState(null)
  React.useEffect(() => {
    const timer = setTimeout(() => setLingeringKind(state.kind), 400)
    return () => { clearTimeout(timer); setLingeringKind(null) }
  }, [state.kind])

  const { iconName, color } = looks[state.kind]
  const title = state.title ?? looks[state.kind].title
  const codicon = name => 'font-codicon codicon codicon-' + name
  // The color of a warning or an error for the leading codicon or warning/error messages shown.
  const tone = color ? { color } : undefined
  // A part of the link. While the edit is being applied, or handled in the editor preview, or the
  // call is being cancelled, no part can be clicked. Otherwise, clicking applies the edit; the link
  // stays clickable once applied, since the server may then ask for confirmation to apply it again,
  // depending on the config.
  const busy = ['pending', 'inEditorPreview', 'cancelling'].includes(state.kind)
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
  // Controls shown right after the link while the edit is being applied.
  const controls = lingeringKind !== state.kind ? [] : {
    pending: () => [action('[cancel]',
      'Cancel the edit, unless it has already been sent to the editor', cancel)],
    cancelling: () => ['Cancelling... ', action('[stop waiting]',
      'Stop waiting to learn whether the edit was applied; it may still be applied', stopWaiting)],
  }[state.kind]?.() ?? []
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
  return h('span', {}, ...parts, ...controls.flatMap(c => [' ', c]), response && h('br'),
    responseLine)
}
"#

/-- Create a new backend for an edit link. This manages semipersistent state, like whether the edit
was applied already. See `editLink` for details. -/
def EditLinkData.new (edit : Lsp.WorkspaceEdit) (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]) :
    CoreM EditLinkData := do
  let edit : CheckableWorkspaceEdit := { toWorkspaceEdit := edit, extraDependencies }
  let baseline? ← if confirmCfg.ifDependenciesChanged then
    let currentFileUri ← Lsp.DocumentUri.approxOfFileName (← getFileName)
    some <$> Baseline.record currentFileUri (← getFileMap) edit
  else pure none
  let cancellation ← CallCancellation.new
  let priorApplication ← IO.mkRef none
  let progress ← IO.mkRef .idle
  return { source := .eager edit, reveal, baseline?, confirmCfg,
           cancellation, priorApplication, progress }

def EditLinkData.pushCodeAction (link : EditLinkData) (ref : Syntax) (title : String) :
    CoreM Unit := do
  let info : EditCodeActionInfo := { link, title }
  Elab.pushInfoLeaf <| .ofCustomInfo { stx := ref, value := .mk info }

/-- Create a widget backed by a `link : EditLinkData`, which manages semipersistent state.
`display` determines the visual content of the link. See `editLink` for more. -/
def EditLinkData.widget (link : EditLinkData) (display : EditLinkDisplay) : CoreM MessageData := do
  let defaultIcon := match link.source with
    | .eager edit | .lazy _ (some edit) => edit.codicon?.getD "edit-sparkle"
    | .lazy _ none => "edit-sparkle"
  let editAsksEditor := match link.source with
    | .eager edit | .lazy _ (some edit) => edit.needsConfirmation
    | .lazy _ none => false
  -- If the link itself requires confirmation, don't add a separate link.
  let display :=
    if editAsksEditor then { display with confirmInEditorDisplay? := none } else display
  let props : EditLinkProps := {
    link := ← WithRpcRef.mk link, display, defaultIcon, editAsksEditor
    lazy := match link.source with
      | .eager _ => false
      | .lazy .. => true }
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

/-- Like `EditLinkData.new`, but for an edit computed by running `mkEdit` when the link is clicked,
in the context in which `EditLinkData.newLazy` is run (see `Deferred.ofCoreM`). If `mkEdit` throws,
the edit is not applied, and the error is shown. While `mkEdit` runs, the link offers to cancel it.

The edit is computed from the files as they are when the link is clicked, and so needs no check
that they are up to date: other files as they are on disk, and the current document as the server
has it, which `mkEdit` sees as its file map (`getFileMap`). Its environment, syntax and info trees
are still those of when the link was made, but they agree with that text up to the end of the
command: an edit before then elaborates the command again, and makes a new link. The edit's text
edits to the current document carry the version of the document it was computed from, so that the
editor refuses them if the document changes before they are applied. Besides the edit, `mkEdit`
can say what else it depends on (see `CheckableWorkspaceEdit.extraDependencies`); a plain
`Lsp.WorkspaceEdit` it returns is coerced.

If `computeNow`, `mkEdit` is also run at once, and its edit is shown by the link (e.g. its codicon)
and recorded like an eager edit (see `Baseline`). When the link is clicked, that edit is applied
unless the files have changed since in a way which `Precheck.stale` notices, in which case `mkEdit`
is run again. If running it at once fails, the link behaves as without `computeNow`.
-/
def EditLinkData.newLazy (mkEdit : CoreM CheckableWorkspaceEdit)
    (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {}) (computeNow := false) : CoreM EditLinkData := do
  let lazy ← Deferred.ofCoreM mkEdit
  let precomputed? ← if computeNow then
      let cancelTk ← match (← read).cancelTk? with
        | some cancelTk => pure cancelTk
        | none => IO.CancelToken.new
      pure (← lazy.run cancelTk).toOption
    else pure none
  -- Recorded whatever `confirmCfg` says, since it also tells when to compute the edit again.
  let baseline? ← precomputed?.mapM fun edit => do
    let currentFileUri ← Lsp.DocumentUri.approxOfFileName (← getFileName)
    Baseline.record currentFileUri (← getFileMap) edit
  let cancellation ← CallCancellation.new
  let priorApplication ← IO.mkRef none
  let progress ← IO.mkRef .idle
  return { source := .lazy lazy precomputed?, reveal, baseline?,
           confirmCfg, cancellation, priorApplication, progress }

/-- Like `editLink`, but computes the edit by running `mkEdit` when the link is clicked:
`EditLinkData.newLazy` followed by `EditLinkData.widget`, whose arguments it takes. If `codeAction?`
is given, the edit is also offered as a code action, which computes it when chosen (see
`EditLinkData.pushCodeAction` and `codeActionEdit`). -/
def lazyEditLink (mkEdit : CoreM CheckableWorkspaceEdit) (display : EditLinkDisplay)
    (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (codeAction? : Option EditCodeAction := none) (computeNow := false) : CoreM MessageData := do
  let link ← EditLinkData.newLazy mkEdit reveal confirmCfg computeNow
  if let some { ref, title } := codeAction? then link.pushCodeAction ref title
  link.widget display

end ImportGraph.Widget
