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
# Edit links

`editLink` creates a `MessageData` widget that applies an `Lsp.WorkspaceEdit` when clicked.
Unlike Lean's "Try this" widget, the edit may touch files other than the current one, including
creating new files. `lazyEditLink` is the same, except that the edit is computed when the link is
clicked, by a metaprogram given when the link is made.

## Why the edit goes through the server

The infoview's own `EditorApi.applyEdit` cannot be used for this: in VS Code it silently drops any
edit which is not a text edit to exactly one file open in a visible editor (vscode-lean4 #702), and
it does not report whether the edit was applied. Instead, the widget calls the RPC method
`applyEditViaServer`, which sends a `workspace/applyEdit` request to the editor and returns the
outcome, so that the widget can tell the user what happened.

## Division of labour

Everything about the edit itself stays on the server, in an `EditLinkData`, which the widget
refers to with a `WithRpcRef` without seeing it. The widget keeps only what it shows: the state of
the link, and the outcome of its latest call to `applyEditViaServer`. The checks the server makes
before and after sending an edit are in `ImportGraph.Widget.EditLink.Check`.

## Confirmation and cancellation

* The user is asked to confirm an edit in the widget itself, which shows why next to links to apply
  it anyway or cancel it (see `precheck`). Applying an edit anyway never lets it overwrite a file.
* Once an edit has been applied, clicking its link again asks the user to confirm applying it again.
  The server records that the edit was applied (`EditLinkData.applied`), so this holds in every
  widget showing the link, including after the infoview is reloaded. A widget asks the server
  whether its link's edit has been applied when it is mounted (`editLinkAppliedViaServer`), e.g.
  when the cursor comes back to its message, so that it shows the link as applied too.
* While an edit is being computed and checked, the link offers to cancel it, with a request of its
  own (see `ImportGraph.CallCancellation`, which also compares this with prior art). The edit is
  then not sent, and a lazy edit's computation is interrupted. The widget keeps waiting for the
  outcome, so that if the edit had already been sent, it learns what the editor did with it. If the
  computation cannot be interrupted, the user may stop waiting instead.
* `Lsp.WorkspaceEdit.requireConfirmation` asks the editor to show the user the edit before applying
  it. (VS Code shows a preview of the change against the editor's copies of the files.) An edit
  link can instead offer this next to its content, as a codicon of its own
  (`EditLinkDisplay.confirmInEditorIcon?`), so that the user can choose. The widget then asks only
  about what the preview does not show (see `Concerns.notShownInPreview`).
* While the edit is being applied from a link, or handled in the editor preview, the link cannot
  apply it again, even from another widget showing it (`EditLinkData.progress`).

VS Code never says why it did not apply an edit, so `applyEditViaServer` guesses the reason from
the edit itself; see `guessNotAppliedReason?`.

## Code actions

An edit link can also offer its edit as a code action, at syntax which its caller chooses (see
`EditLinkData.codeAction`). When the user chooses the code action, a lazy edit is computed, and the
edit is checked with `precheck`, as when the link is clicked (see `codeActionEdit`). The editor then
applies the edit itself, which leaves some things out:

* The editor offers no way to cancel the code action while its edit is being computed.
* The user is asked to confirm an edit in the editor's own preview, with the reason as its
  description, rather than in the widget.
* The server is not told whether the editor applied the edit, so it records only that the code
  action was chosen (see `AppliedStatus.requestedAsCodeAction`).
* No documents are shown once the edit has been applied (see `RevealLocation`).
* An edit which changes the text of files other than the current document cannot be a code action
  yet: Lean core would send it without versions, and vscode-languageclient would reject it (see
  `Lsp.WorkspaceEdit.hasUnversionedTextEdits`).
-/

open ImportGraph Lean Server

public meta section

namespace ImportGraph.Widget

/-- Where an edit link's edit comes from. -/
inductive EditSource where
  /-- The edit was computed when the link was made. -/
  | eager (edit : CheckableWorkspaceEdit)
  /-- The edit is computed when the link is clicked, together with what it depends on. -/
  | lazy (edit : Deferred CheckableWorkspaceEdit)

/-- What the editor shows once an edit link's edit has been applied, after opening the files whose
changes the edit left unsaved (see `documentsToShow`). -/
inductive RevealLocation where
  /-- Nothing: the current document is shown again, if other files were opened. -/
  | none
  /-- The start of the topmost change to the first file which the edit changes (see
  `Lsp.WorkspaceEdit.firstEditLocation?`), or, if it changes none, nothing. -/
  | firstEdit
  /-- The location `loc`, in the files as they are after the edit. -/
  | location (loc : Lsp.Location)
deriving Inhabited, BEq

/-- The documents to show, in order, once `edit` has been applied from the document `doc`, leaving
its changes to the files `unsaved` unsaved: first those files, so that the user sees that they need
saving (the editor cannot be asked to save them), and then where `reveal` says. -/
def documentsToShow (doc : DocumentMeta) (edit : Lsp.WorkspaceEdit)
    (unsaved : Array Lsp.DocumentUri) (reveal : RevealLocation) : Array Lsp.ShowDocumentParams :=
  let opened := unsaved.map ({ uri := · })
  let location? := match reveal with
    | .none => none
    | .firstEdit => edit.firstEditLocation?
    | .location loc => some loc
  match location? with
  | some loc => opened.push { uri := loc.uri, selection? := loc.range }
  | none => if opened.isEmpty then #[] else opened.push { uri := doc.uri }

/-- What is under way with an edit link's edit from the link: whether the edit has been sent to the
editor, which has not yet replied, and how the editor is handling it. -/
inductive EditProgress where
  /-- Nothing: the editor has no request to apply the edit from the link. -/
  | idle
  /-- The edit has been sent to the editor, which applies it without asking the user. -/
  | applying
  /-- The edit has been sent to the editor, which is handling it in its preview, where the user
  confirms or discards it. The editor may leave it there for as long as the user does neither, e.g.
  if the user closes the preview. -/
  | inEditorPreview
deriving Inhabited, BEq, Repr

/-- Why the edit cannot be applied again while `progress` is under way, unless it is idle. -/
def EditProgress.busyReason? : EditProgress → Option String
  | .idle => none
  | .applying => "This edit is already being applied."
  | .inEditorPreview => "This edit is already being handled in the editor preview."

/-- What the server knows about an edit link. The widget refers to it with a `WithRpcRef`, without
seeing it. -/
structure EditLinkData where
  /-- The edit, with what it depends on, or how to compute it. -/
  source : EditSource
  /-- The label which the editor gives the edit in its menus, windows and dialogs, e.g. in its undo
  stack, or when it asks the user to confirm the edit. -/
  editorLabel? : Option String
  /-- What the editor shows once the edit has been applied. -/
  reveal : RevealLocation
  /-- What the files the edit depends on were like when the link was made, if they are to be
  checked (see `precheck`): if `confirmCfg.ifDependenciesChanged`. -/
  baseline? : Option Baseline
  /-- Why the editor did not apply the edit, if neither the editor nor `guessNotAppliedReason?` can
  say. -/
  notAppliedHint : String
  /-- Which concerns the user is asked to confirm the edit despite, before it is sent (see
  `precheck`). -/
  confirmCfg : ConfirmConfig
  /-- How the widget cancels its calls to `applyEditViaServer`. -/
  cancellation : CallCancellation
  /-- Whether, and how, the edit has been applied from this link, by any widget showing it or by its
  code action. -/
  applied : IO.Ref AppliedStatus
  /-- What is under way with the edit from this link, by any widget showing it. While anything is,
  `applyEditViaServer` does not send it again (see `EditLinkData.claimFor`). -/
  progress : IO.Ref EditProgress
deriving TypeName

/-- What became of an edit which the user asked to apply. -/
inductive ApplyEditOutcome where
  /-- The editor applied the edit. The widget then shows the documents `toShow`, in order (see
  `documentsToShow`). -/
  | applied (toShow : Array Lsp.ShowDocumentParams)
  /-- The editor did not apply the edit, because of `reason`, e.g. since the user declined it, or
  the link was busy (see `EditLinkData.claimFor`). Clicking the link again may apply it. -/
  | notApplied (reason : String)
  /-- The editor answered the request to apply the edit with an error, or with a reply which could
  not be read, as `reason` says. -/
  | failed (reason : String)
  /-- The edit was not sent, since the editor cannot apply it as intended, because of `reason` (see
  `Precheck.unsupported`). -/
  | unsupported (reason : String)
  /-- The edit was not applied, since it would create files which already exist, named by `reason`
  (see `Precheck.filesAlreadyExist`). Clicking the link again may apply it once they are gone. -/
  | filesAlreadyExist (reason : String)
  /-- The edit was not sent to the editor, since it needs confirmation by the user, because of
  `reason`. -/
  | unconfirmed (reason : String)
  /-- The edit was not sent to the editor, since the user cancelled it first. -/
  | cancelled
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- What the edit link says if the editor did not apply its edit, and neither the editor nor
`guessNotAppliedReason?` nor the caller of `editLink` can say why. -/
def defaultNotAppliedHint : String :=
  "The editor did not apply the edit, and did not say why."

/-- Continues with `k`, unless `cancelTk` has been set, in which case the outcome is `.cancelled`.
Marks a point up to which a call to `applyEditViaServer` can be cancelled. -/
def unlessCancelled (cancelTk : IO.CancelToken) (k : RequestM (RequestTask ApplyEditOutcome)) :
    RequestM (RequestTask ApplyEditOutcome) := do
  if ← cancelTk.isSet then return ServerTask.pure <| .ok .cancelled
  k

/-- Claims `link` for sending `edit` to the editor, which handles it as `edit` says: in its preview
if it needs confirmation, and otherwise by applying it (see `EditLinkData.progress`). Returns why
not if something is already under way with the edit from `link` (see `EditProgress.busyReason?`).
The claim is released by setting `link.progress` to `.idle` once the editor has replied. -/
def EditLinkData.claimFor (link : EditLinkData) (edit : Lsp.WorkspaceEdit) :
    BaseIO (Option String) :=
  link.progress.modifyGet fun
    | .idle => (none, if edit.needsConfirmation then .inEditorPreview else .applying)
    | current => (current.busyReason?, current)

/-- Checks `edit`, the edit of the link `link`, with `precheck`. Unless it is refused, or has
concerns which the link asks the user to confirm it despite (`EditLinkData.confirmCfg`) and the user
has not confirmed (`force`), asks the editor to apply it by sending it a `workspace/applyEdit`
request. If `confirmInEditor`, the edit is marked with `Lsp.WorkspaceEdit.requireConfirmation`
first, labelled with the link's `editorLabel?`. If the editor is to ask the user to confirm the
edit, the user is asked only about the concerns which the editor's preview does not show (see
`Concerns.notShownInPreview`). If `cancelTk` is set before the edit is sent, it is not sent. While
the editor has not yet replied to a request to apply the edit from the link, e.g. from another
widget showing it, the edit is not sent again (see `EditLinkData.claimFor`).

Edits to the text of the current document are given its current version (see
`Lsp.WorkspaceEdit.fillMissingVersion`), so that they are not applied if it has
changed since. If the editor applies the edit, the outcome lists the documents to show (see
`documentsToShow`). If it does not, the edit was refused if it would create a file which now exists
(see `alreadyExistingCreatedFiles`).
Otherwise, if the editor gives no reason, guesses the reason with `guessNotAppliedReason?`, or else
gives the link's `notAppliedHint`. -/
def applyChecked (link : EditLinkData) (edit : CheckableWorkspaceEdit)
    (force confirmInEditor : Bool) (cancelTk : IO.CancelToken) :
    RequestM (RequestTask ApplyEditOutcome) := do
  let doc := (← RequestM.readDoc).meta
  let caps := (← read).initParams.capabilities
  let edit : CheckableWorkspaceEdit := if confirmInEditor then
      let label := link.editorLabel?.getD "Apply edit"
      { edit with toWorkspaceEdit := edit.requireConfirmation label }
    else edit
  match ← precheck caps doc edit link.baseline? (← link.applied.get) with
  | .unsupported reason => return ServerTask.pure <| .ok (.unsupported reason)
  | .filesAlreadyExist files =>
    return ServerTask.pure <| .ok (.filesAlreadyExist (alreadyExistingFilesMessage files))
  | .concerns found =>
    unless force do
      let toConfirm := found.filter link.confirmCfg
      -- The editor's own confirmation, if it asks for one, shows the rest.
      let toConfirm := if edit.needsConfirmation then toConfirm.notShownInPreview else toConfirm
      unless toConfirm.isEmpty do
        return ServerTask.pure <| .ok (.unconfirmed toConfirm.message)
    unlessCancelled cancelTk do
    -- Attach the version of the document we just checked, so that the editor
    -- refuses the edits to it if the document changes before the edits are applied.
    let edit := edit.fillMissingVersion doc
    -- Determine which files are left unsaved
    let others := edit.textEditedFiles.filter (!·.normEq doc.uri)
    let before ← FileSnapshot.take <| others.foldl (init := ∅) (·.insert · #[.whole])
    let params : Lsp.ApplyWorkspaceEditParams := { label? := link.editorLabel?, edit }
    -- Claim the link until the editor replies, so that the edit is not sent twice at once.
    if let some reason ← link.claimFor edit then
      return ServerTask.pure <| .ok (.notApplied reason)
    let release : BaseIO Unit := link.progress.set .idle
    let response ← try
        RequestM.sendServerRequest Json Lsp.ApplyWorkspaceEditResult
          "workspace/applyEdit" params._toJsonWithNullVersions
      catch e => release; throw e
    RequestM.mapTaskCheap response fun response => do
      release
      match response with
      | .success result =>
        if result.applied then
          link.applied.set .applied
          return .applied <| documentsToShow doc edit (← before.filesNotReceivingText) link.reveal
        let existing ← alreadyExistingCreatedFiles edit
        unless existing.isEmpty do return .filesAlreadyExist (alreadyExistingFilesMessage existing)
        let reason? := result.failureReason? <|> guessNotAppliedReason? doc edit
        return .notApplied (reason?.getD link.notAppliedHint)
      | .failure .parseError msg => return .failed s!"The editor's reply could not be read: {msg}"
      | .failure _ msg => return .failed s!"The editor reported an error: {msg}"

/-- The parameters of `applyEditViaServer`. -/
structure ApplyEditParams where
  /-- The link whose edit to apply. -/
  link : WithRpcRef EditLinkData
  /-- Whether the user has confirmed the edit, so that it is sent despite its concerns (see
  `precheck`). -/
  force : Bool := false
  /-- Whether the editor should ask the user to confirm the edit before applying it (see
  `EditLinkDisplay.confirmInEditorIcon?`). -/
  confirmInEditor : Bool := false
  /-- The ID the widget gave this call, for cancelling it (see `CallCancellation`). -/
  call : String
deriving RpcEncodable

/-- Applies the edit of an edit link, computing it first if it is lazy, with `applyChecked`.

Until the edit is sent to the editor, `cancelEditViaServer` can cancel this call: then the edit is
not sent, a lazy edit's computation is interrupted (see `Deferred.run`), and the outcome is
`.cancelled`. Once the edit has been sent, the call cannot be cancelled, and its outcome is what the
editor did. Either way, the widget learns what happened. -/
@[server_rpc_method]
public def applyEditViaServer (p : ApplyEditParams) : RequestM (RequestTask ApplyEditOutcome) := do
  let link := p.link.val
  let cancelTk ← link.cancellation.token p.call
  let outcome ← unlessCancelled cancelTk do
    match link.source with
    | .eager edit => applyChecked link edit p.force p.confirmInEditor cancelTk
    | .lazy lazy =>
      let computed ← RequestM.asTask (lazy.run cancelTk : IO _)
      RequestM.bindRequestTaskCheap computed fun result => unlessCancelled cancelTk do
        match result with
        | .ok edit => applyChecked link edit p.force p.confirmInEditor cancelTk
        | .error msg =>
          return ServerTask.pure <| .ok (.notApplied s!"Could not compute the edit: {msg}")
  RequestM.mapTaskCheap outcome fun result => do
    link.cancellation.finish p.call
    match result with
    | .ok outcome => return outcome
    | .error e => throw e

/-- The parameters of `cancelEditViaServer`. -/
structure CancelEditParams where
  /-- The link whose call to cancel. -/
  link : WithRpcRef EditLinkData
  /-- The ID of the call to `applyEditViaServer` to cancel. -/
  call : String
deriving RpcEncodable

/-- Cancels the call `p.call` to `applyEditViaServer` of an edit link, whether or not that call
has started. Returns at once; the call itself returns `.cancelled` if it had not yet sent the
edit to the editor. -/
@[server_rpc_method]
public def cancelEditViaServer (p : CancelEditParams) : RequestM (RequestTask Bool) := do
  p.link.val.cancellation.cancel p.call
  return ServerTask.pure <| .ok true

/-- The text shown on hover over a link whose edit has been applied as `status` says, if it has. -/
def AppliedStatus.hoverText? : AppliedStatus → Option String
  | .notApplied => none
  | .applied => "Edit applied"
  | .requestedAsCodeAction => "Edit requested as code action"

/-- If the edit of the link `link` has been applied (see `EditLinkData.applied`), the text to show
on hover over it. For a widget which has just been mounted: the infoview mounts a message's widgets
afresh whenever it shows the message again, e.g. when the cursor comes back to it, and the widget's
own state starts afresh. -/
@[server_rpc_method]
public def editLinkAppliedViaServer (link : WithRpcRef EditLinkData) :
    RequestM (RequestTask (Option String)) := do
  return ServerTask.pure <| .ok (← link.val.applied.get).hoverText?

/-- A code action which offers an edit link's edit, besides the link itself (see `editLink`). -/
structure EditCodeAction where
  /-- The syntax at which the code action is offered: whenever the cursor or selection is on one of
  its lines. -/
  ref : Syntax
  /-- The title of the code action. -/
  title : String

/-- The info tree entry for an `EditCodeAction`, which `editLinkCodeActions` looks for. -/
structure EditCodeActionInfo where
  /-- The link whose edit the code action offers. -/
  link : EditLinkData
  /-- The title of the code action. -/
  title : String
deriving TypeName

/-- The edit which the code action of `link`, titled `title`, gives the editor to apply from the
document `doc` when the user chooses it, or why it gives none.

It gives none while something is under way with the edit from the link (see
`EditLinkData.progress`). Otherwise, a lazy edit is computed first, without a way to cancel it. The
edit is then checked with `precheck`, as when the link is clicked. If it needs confirmation, it is
marked with `Lsp.WorkspaceEdit.requireConfirmation`, so that the editor asks the user to confirm it,
with the reason as its description. It is refused if the editor cannot ask, or if it changes the
text of files other than `doc` (see `Lsp.WorkspaceEdit.hasUnversionedTextEdits`). -/
def codeActionEdit (caps : Lsp.ClientCapabilities) (doc : DocumentMeta) (link : EditLinkData)
    (title : String) : IO (Except String Lsp.WorkspaceEdit) := do
  if let some reason := (← link.progress.get).busyReason? then return .error reason
  match link.source with
  | .eager edit => check edit
  | .lazy lazy =>
    match ← lazy.run (← IO.CancelToken.new) with
    | .ok edit => check edit
    | .error msg => return .error s!"Could not compute the edit: {msg}"
where
  /-- Checks the edit `edit` of `link`, as above. -/
  check (edit : CheckableWorkspaceEdit) : IO (Except String Lsp.WorkspaceEdit) := do
    let versioned (edit : Lsp.WorkspaceEdit) := edit.fillMissingVersion doc
    if (versioned edit.toWorkspaceEdit).hasUnversionedTextEdits then
      return .error "This edit cannot be applied as a code action, since it changes the text of \
        files other than the current document; click its link instead."
    match ← precheck caps doc edit link.baseline? (← link.applied.get) with
    | .unsupported reason => return .error reason
    | .filesAlreadyExist files => return .error (alreadyExistingFilesMessage files)
    | .concerns found =>
      let toConfirm := found.filter link.confirmCfg
      if toConfirm.isEmpty then return .ok (versioned edit.toWorkspaceEdit)
      let reason := toConfirm.message
      let edit := edit.requireConfirmation title reason
      if let some unsupported := edit.unsupportedReason? caps then
        return .error s!"{reason} {unsupported}"
      return .ok (versioned edit)

/-- Offers the code actions of the edit links whose syntax (see `EditCodeAction.ref`) is on the
lines of `params.range`.

When one is chosen, `codeActionEdit` gives its edit, and the link records that its code action was
chosen (see `AppliedStatus.requestedAsCodeAction`). If it gives none, the editor is asked to show
why, with a `window/showMessageRequest` request whose response is not awaited. Lean computes the
code actions again when one is chosen (see `Lean.Server.handleCodeActionResolve`), so the document
is then as it is at that moment. -/
@[code_action_provider]
def editLinkCodeActions : CodeActionProvider := fun params snap => do
  let rc ← read
  let doc := rc.doc.meta
  let caps := rc.initParams.capabilities
  let infos := snap.infoTree.foldInfo (init := #[]) fun _ info infos => Id.run do
    let .ofCustomInfo { stx, value } := info | infos
    let some codeAction := value.get? EditCodeActionInfo | infos
    let some range := stx.getRange? | infos
    let range := doc.text.utf8RangeToLspRange range
    let overlaps :=
      range.start.line ≤ params.range.end.line && params.range.start.line ≤ range.end.line
    unless overlaps do return infos
    infos.push codeAction
  return infos.map fun { link, title } => {
    eager := { title, kind? := "quickfix" }
    lazy? := some do
      match ← codeActionEdit caps doc link title with
      | .ok edit =>
        link.applied.set .requestedAsCodeAction
        return { title, kind? := "quickfix", edit? := edit }
      | .error reason =>
        let message : Lsp.ShowMessageRequestParams :=
          { type := .warning, message := reason, actions? := none }
        let request := RequestM.sendServerRequest Lsp.ShowMessageRequestParams Json
          "window/showMessageRequest" message
        discard <| EIO.toIO (fun e => .userError e.message) (request.run rc)
        return { title, kind? := "quickfix" } }

/-- Which side of the content of an edit link another of its parts is on (see
`EditLinkDisplay`). -/
inductive EditLinkDisplay.Side where
  | before
  | after
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- What an edit link shows, which applies its edit when clicked: text, with or without a preceding
codicon, or a codicon alone. The codicon itself is chosen separately (see `EditLinkData.widget`).

Unlike e.g. an `Option String` for the text and a `hasIcon : Bool`, this cannot describe content
which shows nothing at all. -/
inductive EditLinkDisplay.Content where
  /-- Displays `s`, preceded by a codicon if `hasIcon` is true.

  `(s : EditLinkDisplay.Content)` is `.text s`, with a codicon. -/
  | text (s : String) (hasIcon := true)
  /-- Displays just a codicon. -/
  | iconOnly
deriving Inhabited, BEq, Repr

namespace EditLinkDisplay.Content

instance : Coe String EditLinkDisplay.Content where
  coe s := .text s

/-- The text displayed, if any. -/
def text? : EditLinkDisplay.Content → Option String
  | .text s _ => s
  | .iconOnly => none

/-- Encodes `.text s hasIcon` as `{"text": s, "hasIcon": hasIcon}` and `.iconOnly` as
`"iconOnly"`. -/
instance : ToJson EditLinkDisplay.Content where
  toJson
    | .text s hasIcon => Json.mkObj [("text", s), ("hasIcon", hasIcon)]
    | .iconOnly => "iconOnly"

instance : FromJson EditLinkDisplay.Content where
  fromJson? json := do
    if json == "iconOnly" then return .iconOnly
    return .text (← json.getObjValAs? String "text") (← json.getObjValAs? Bool "hasIcon")

end EditLinkDisplay.Content

/-- A codicon next to the content of an edit link which applies the edit after the editor has
asked the user to confirm it, as `Lsp.WorkspaceEdit.requireConfirmation` makes it. (VS Code shows a
preview of the change.) Its confirmation is labelled with the link's `editorLabel?`.

If the edit itself already asks the editor to confirm it (see
`Lsp.WorkspaceEdit.requireConfirmation`), clicking the content does so too, and this codicon adds
nothing. -/
structure EditLinkDisplay.ConfirmInEditorIcon where
  /-- Which side of the content it is on. -/
  side : EditLinkDisplay.Side := .after
  /-- The codicon, named as at https://microsoft.github.io/vscode-codicons/dist/codicon.html: by
  default, `surround-with`. -/
  icon : String := "surround-with"
  /-- The text shown on hover. -/
  hoverText : String := "Review and apply in editor preview"
deriving Inhabited, BEq, Repr, ToJson, FromJson

/-- How an edit link is displayed: its content, which applies the edit when clicked, and, if
`confirmInEditorIcon?` is given, a codicon next to it which applies the edit after the editor has
asked the user to confirm it.

The link's status, e.g. a check once the edit has been applied, is shown by the content's codicon
(see `EditLink`), and concerns both parts: while the edit is being applied, neither can be clicked.

`(s : EditLinkDisplay)` is `{ content := .text s }`, displayed as `s` preceded by a codicon. -/
structure EditLinkDisplay where
  /-- What the link shows, which applies the edit when clicked. -/
  content : EditLinkDisplay.Content
  /-- The codicon which applies the edit after the editor has asked the user to confirm it, if
  any. -/
  confirmInEditorIcon? : Option EditLinkDisplay.ConfirmInEditorIcon := none
deriving Inhabited, BEq, Repr, ToJson, FromJson

namespace EditLinkDisplay

instance : Coe Content EditLinkDisplay where
  coe content := { content }

instance : Coe String EditLinkDisplay where
  coe s := { content := .text s }

/-- Displays `s`, preceded by a codicon if `hasIcon` is true, with no other codicon. -/
abbrev text (s : String) (hasIcon := true) : EditLinkDisplay :=
  { content := .text s hasIcon }

/-- Displays just a codicon, with no other codicon. -/
abbrev iconOnly : EditLinkDisplay :=
  { content := .iconOnly }

/-- The text displayed, if any. -/
def text? (display : EditLinkDisplay) : Option String :=
  display.content.text?

end EditLinkDisplay

/--
Props for the edit link widget.

* `link`: the link, for `applyEditViaServer` and `cancelEditViaServer`.
* `display`: how the link is displayed.
* `icon`: the codicon shown while idle.
* `hoverText`: the text shown on hover while idle.
* `editAsksEditor`: whether the edit itself asks the editor to confirm it (see
  `Lsp.WorkspaceEdit.needsConfirmation`), so that clicking any part of the link has the editor ask.
  It is false for a lazy edit, which is not known until it is computed.
* `lazy`: whether the edit is computed when the link is clicked (see `EditSource`).
-/
structure EditLinkProps where
  link : WithRpcRef EditLinkData
  display : EditLinkDisplay
  icon : String
  hoverText : String
  editAsksEditor : Bool
  lazy : Bool
deriving Server.RpcEncodable

/-- The edit link widget. Renders `display` as a link which applies an edit via
`applyEditViaServer`, and the codicon `display.confirmInEditorIcon?`, if given, as a link which does
the same with `confirmInEditor`. With `.iconOnly`, the content's codicon is itself the link. That
codicon shows the link's status, e.g. a check once the edit has been applied; whenever the status is
not idle, it is shown, even with `.text s (hasIcon := false)`. While the edit is being applied,
neither link can be clicked. Only the status codicon takes the color of a warning or an error, not
the link's text. Below the link, on a line of its own which begins with `warning:` or `error:`, it
shows

* why the edit needs confirmation, followed on a line of their own by links to apply it anyway or
  cancel it;
* why the edit was not applied, if it was not.

While the edit is being applied, the link is followed by a link to cancel it, and while cancelling,
by a link to stop waiting for the outcome.

Once the edit has been applied, it shows the documents which the server says to show. -/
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

export default function ({ link, display, icon, hoverText, editAsksEditor, lazy }) {
  // How the link looks in each kind of state.
  const looks = {
    idle:        { iconName: icon, title: hoverText },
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
      title: 'Edit not applied: the editor reported an error', color: err },
    unsupported: { iconName: 'error',
      title: 'Edit not applied: the editor does not support it', color: err },
    error:       { iconName: 'error',
      title: 'Request to the Lean server failed; see the developer console', color: err },
  }
  const ec = React.useContext(EditorContext)
  const rs = useRpcSession()
  // The link's state: `{ kind }`, with `reason` if `kind` is 'unconfirmed', 'notApplied' or
  // 'error'. Mostly an outcome of `applyEditViaServer`, with whether it was asked to have the
  // editor confirm the edit (`confirmInEditor`), so that applying it anyway does the same.
  const [state, setState] = React.useState({ kind: 'idle' })
  // The latest 'applied' state, which cancelling returns to.
  const lastApplied = React.useRef(null)
  const settled = () => lastApplied.current ?? { kind: 'idle' }
  // The ID of the call to `applyEditViaServer` being waited for, if any. The outcomes of other
  // calls, which the user stopped waiting for, are ignored.
  const call = React.useRef(null)

  // When mounted, asks the server whether the edit has been applied already, from this or another
  // widget showing the link, or as a code action, and if so, what to say on hover. Changes nothing
  // if the user has clicked in the meantime.
  React.useEffect(() => {
    let mounted = true
    rs.call('ImportGraph.Widget.editLinkAppliedViaServer', link)
      .then(title => {
        if (!mounted || title == null) return
        const appliedState = { kind: 'applied', title }
        lastApplied.current ??= appliedState
        setState(current => current.kind === 'idle' ? appliedState : current)
      })
      .catch(e => console.warn('Lean widget ImportGraph.Widget.editLink failed to get status:', e))
    return () => { mounted = false }
  }, [rs, link])

  const apply = async (force, confirmInEditor) => {
    const id = newCallId()
    call.current = id
    // If the editor asks the user to confirm the edit, in its preview, it may leave the edit there
    // for as long as the user takes, so the wait is shown as that. A lazy edit is computed first,
    // which can be cancelled, and the widget cannot tell when it is sent, so its wait is shown as
    // pending throughout.
    setState({ kind: !lazy && (confirmInEditor || editAsksEditor) ? 'inEditorPreview' : 'pending' })
    let outcome
    try {
      outcome = await rs.call('ImportGraph.Widget.applyEditViaServer',
        { link, force, confirmInEditor, call: id })
    } catch (e) {
      if (id !== call.current) return
      call.current = null
      console.warn('Lean widget ImportGraph.Widget.editLink failed:', e)
      setState({ kind: 'error', reason: 'Could not apply the edit; see the developer console.' })
      return
    }
    if (id !== call.current) return
    call.current = null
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
    } else setState({ ...outcome, confirmInEditor })
  }

  // Asks the server to cancel the call being waited for, and keeps waiting for its outcome: if the
  // edit had already been sent to the editor, the outcome says what the editor did with it.
  const cancel = () => {
    setState({ kind: 'cancelling' })
    rs.call('ImportGraph.Widget.cancelEditViaServer', { link, call: call.current })
      .catch(e => console.warn('Lean widget ImportGraph.Widget.editLink failed to cancel:', e))
  }

  // Stops waiting for the call, e.g. if it is computing an edit which cannot be interrupted.
  const stopWaiting = () => {
    call.current = null
    setState(settled())
  }

  const { iconName, title, color } = looks[state.kind]
  const codicon = name => 'font-codicon codicon codicon-' + name
  // The color of a warning or an error, which only codicons and the response's text take.
  const tone = color ? { color } : undefined
  // A part of the link. While the edit is being applied, or handled in the editor preview, or the
  // call is being cancelled, no part can be clicked. Otherwise, clicking applies the edit; the link
  // stays clickable once applied, since the server then asks for confirmation to apply it again.
  const busy = ['pending', 'inEditorPreview', 'cancelling'].includes(state.kind)
  const part = (confirmInEditor, partTitle, className, style, ...children) => busy
    ? h('span', { title, className, style }, ...children)
    : h('a', { onClick: () => void apply(false, confirmInEditor), title: partTitle,
        className: 'link pointer dim ' + className, style }, ...children)

  // A margin of `width` on one side of a codicon, which sets it off from what is next to it: 0.4em
  // between the status codicon and the text, and 0.2em beside the confirm-in-editor codicon.
  const gap = (side, width) => side === 'after' ? { marginRight: width } : { marginLeft: width }
  // Icon-only: the codicon is the content. Otherwise, its text is preceded by the codicon if
  // asked for, or if there is a state to show.
  const { content, confirmInEditorIcon: confirmIcon } = display
  const showIcon = content === 'iconOnly' || content.hasIcon || state.kind !== 'idle'
  const contentPart = content === 'iconOnly'
    ? part(false, title, codicon(iconName), tone)
    : part(false, title, '', undefined,
        showIcon &&
          h('span', { className: codicon(iconName), style: { ...tone, ...gap('after', '0.4em') } }),
        content.text)
  const confirmPart = confirmIcon && part(true, confirmIcon.hoverText, codicon(confirmIcon.icon),
    gap(confirmIcon.side === 'before' ? 'after' : 'before', '0.2em'))
  const parts = !confirmIcon ? [contentPart]
    : confirmIcon.side === 'before' ? [confirmPart, contentPart] : [contentPart, confirmPart]

  const action = (text, title, onClick) =>
    h('a', { onClick, title, className: 'link pointer dim' }, text)
  // Controls shown right after the link while the edit is being applied.
  const controls = {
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
        () => void apply(true, state.confirmInEditor)),
      action('[cancel]', 'Do not apply the edit', () => setState(settled()))] }),
    notApplied: () => ({ severity: 'warning', role: 'status', actions: [] }),
    filesAlreadyExist: () => ({ severity: 'warning', role: 'status', actions: [] }),
    failed: () => ({ severity: 'error', role: 'alert', actions: [] }),
    unsupported: () => ({ severity: 'error', role: 'alert', actions: [] }),
    error: () => ({ severity: 'error', role: 'alert', actions: [] }),
  }[state.kind]?.()
  // On a line of its own below the link, after a line break. (A block would end its line too, so
  // that a newline after the widget in its message would leave an empty line.)
  // Its links, if any, follow on a line of their own.
  const responseLine = response && h('span', { role: response.role },
    h('span', { style: tone }, `${response.severity}: ${state.reason}`),
    ...(response.actions.length > 0
      ? [h('br'), ...response.actions.flatMap((a, i) => i > 0 ? [' ', a] : [a])] : []))
  return h('span', {}, ...parts, ...controls.flatMap(c => [' ', c]), response && h('br'),
    responseLine)
}
"#

/-- The data of an edit link for `edit`, for one or more widgets (see `EditLinkData.widget`), which
then share it: in particular, once the edit has been applied from one of them, applying it from any
of them asks for confirmation (see `EditLinkData.applied`), and while it is being applied from one
of them, or handled in the editor preview, none of them can apply it (see `EditLinkData.progress`).

* `editorLabel?` is the label which the editor gives the edit in its menus, windows and dialogs,
  e.g. in its undo stack, or when it asks the user to confirm the edit (see
  `EditLinkDisplay.ConfirmInEditorIcon`).
* `notAppliedHint?` is shown if the editor does not apply the edit, and neither the editor nor
  `applyEditViaServer` can say why (see `guessNotAppliedReason?`).
* `reveal` is what the editor shows once the edit has been applied: by default, the start of its
  first change (see `RevealLocation`). Before that, the files whose changes the edit left unsaved
  are opened, so that the user sees that they need saving (see `documentsToShow`).
* `confirmCfg` says which concerns the user is asked to confirm the edit despite (see `Concerns`);
  by default, all of them:
  * `ifAlreadyApplied`: the edit has already been applied from this link;
  * `ifDependenciesChanged`: what the edit depends on in a file has changed by the time the link is
    clicked (see `Baseline` and `editDependencies`). For the current document, this is the Lean
    server's copy, which includes unsaved changes; for other files, it is the file on disk. Without
    it, the files are not read when the link is made;
  * `ifDependsOnDiskText`: the edit depends on text which the server read from disk, which an
    editor buffer, if there is one, may differ from (see `diskTextDependencies`).

  When the editor asks the user to confirm the edit, it shows where the edit's changes land, so
  the user is asked only about what it does not show (see `Concerns.notShownInPreview`).
* `extraDependencies` is what else the edit depends on, besides what it changes, e.g. the
  declaration below an insertion (see `CheckableWorkspaceEdit.extraDependencies`).

See `Lsp.WorkspaceEdit.createFile`, `Lsp.WorkspaceEdit.insertTextAt` and
`Lsp.WorkspaceEdit.requireConfirmation` for constructing edits, and `EditLinkData.newLazy` for
computing the edit when the link is clicked. -/
def EditLinkData.new (edit : Lsp.WorkspaceEdit) (editorLabel? : Option String := none)
    (notAppliedHint? : Option String := none) (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[]) :
    CoreM EditLinkData := do
  let edit : CheckableWorkspaceEdit := { toWorkspaceEdit := edit, extraDependencies }
  let baseline? ← if confirmCfg.ifDependenciesChanged then
    some <$> Baseline.take (← getFileMap) edit
  else pure none
  let cancellation ← CallCancellation.new
  let notAppliedHint := notAppliedHint?.getD defaultNotAppliedHint
  let applied ← IO.mkRef .notApplied
  let progress ← IO.mkRef .idle
  return { source := .eager edit, editorLabel?, reveal, baseline?, notAppliedHint, confirmCfg,
           cancellation, applied, progress }

/-- Offers the edit of `link` as a code action titled `title`, at the syntax `ref`: whenever the
cursor or selection is on one of its lines (see `editLinkCodeActions`). -/
def EditLinkData.codeAction (link : EditLinkData) (ref : Syntax) (title : String) : CoreM Unit := do
  let info : EditCodeActionInfo := { link, title }
  Elab.pushInfoLeaf <| .ofCustomInfo { stx := ref, value := .mk info }

/-- Builds a `MessageData` widget which applies the edit of `link` when clicked, and then shows
whether the editor applied it. Several widgets can be built for the same `link`, e.g. in different
messages.

* `display` is how the link is displayed (see `EditLinkDisplay`): its content, and optionally a
  codicon next to it which has the editor ask the user to confirm the edit before applying it. A
  `String` is displayed as text preceded by the codicon.
* `icon` is the codicon shown while idle, if given; by default, the one for what the edit does
  (see `Lsp.WorkspaceEdit.codicon?`), or `edit-sparkle` if it does nothing or is lazy. It turns into
  a check once the edit has been applied. Codicons are named as at
  https://microsoft.github.io/vscode-codicons/dist/codicon.html; a name which is not a codicon
  renders as nothing.
* `hoverText` is the text shown on hover over the content while idle: by default, "Apply edit".
-/
def EditLinkData.widget (link : EditLinkData) (display : EditLinkDisplay)
    (icon : Option String := none) (hoverText := "Apply edit") : CoreM MessageData := do
  let icon := icon.getD <| match link.source with
    | .eager edit => edit.codicon?.getD "edit-sparkle"
    | .lazy _ => "edit-sparkle"
  let props : EditLinkProps := {
    link := ← WithRpcRef.mk link, display, icon, hoverText
    editAsksEditor := match link.source with
      | .eager edit => edit.needsConfirmation
      | .lazy _ => false
    lazy := match link.source with
      | .eager _ => false
      | .lazy _ => true }
  return .ofWidget
    (← Widget.WidgetInstance.ofHash EditLink.javascriptHash <|
      Server.RpcEncodable.rpcEncode props)
    m!"[click-to-edit]{if let some text := display.text? then m!" {text}" else m!""}"

/-- Builds a `MessageData` widget which applies `edit` when clicked, and then shows whether the
editor applied it: `EditLinkData.new` followed by `EditLinkData.widget`, whose arguments it takes.
If `codeAction?` is given, the edit is also offered as a code action (see
`EditLinkData.codeAction`). -/
def editLink (edit : Lsp.WorkspaceEdit) (display : EditLinkDisplay)
    (icon : Option String := none) (hoverText := "Apply edit")
    (editorLabel? : Option String := none) (notAppliedHint? : Option String := none)
    (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {})
    (extraDependencies : Array (Lsp.DocumentUri × FileRegion) := #[])
    (codeAction? : Option EditCodeAction := none) : CoreM MessageData := do
  let link ←
    EditLinkData.new edit editorLabel? notAppliedHint? reveal confirmCfg extraDependencies
  if let some { ref, title } := codeAction? then link.codeAction ref title
  link.widget display icon hoverText

/-- Like `EditLinkData.new`, but for an edit computed by running `mkEdit` when the link is clicked,
in the context in which `EditLinkData.newLazy` is run (see `Deferred.ofCoreM`). If `mkEdit` throws,
the edit is not applied, and the error is shown. While `mkEdit` runs, the link offers to cancel it.

The edit is computed from the files as they are on disk when the link is clicked, and so needs no
check that they are up to date. The current document is the exception: `mkEdit` sees it as it was
when the link was made (e.g. through `getFileMap`). So if `confirmCfg.ifDependenciesChanged` is
true (the default), the user is asked to confirm an edit to the current document if what the edit
depends on in it has changed since then (see `Baseline`). Besides the edit, `mkEdit` can say what
else it depends on there (see `CheckableWorkspaceEdit.extraDependencies`); a plain
`Lsp.WorkspaceEdit` it returns is coerced.
-/
def EditLinkData.newLazy (mkEdit : CoreM CheckableWorkspaceEdit)
    (editorLabel? : Option String := none) (notAppliedHint? : Option String := none)
    (reveal : RevealLocation := .firstEdit)
    (confirmCfg : ConfirmConfig := {}) : CoreM EditLinkData := do
  let baseline? : Option Baseline ←
    if confirmCfg.ifDependenciesChanged then pure <| some { document := ← getFileMap }
    else pure none
  let lazy ← Deferred.ofCoreM mkEdit
  let cancellation ← CallCancellation.new
  let notAppliedHint := notAppliedHint?.getD defaultNotAppliedHint
  let applied ← IO.mkRef .notApplied
  let progress ← IO.mkRef .idle
  return { source := .lazy lazy, editorLabel?, reveal, baseline?, notAppliedHint, confirmCfg,
           cancellation, applied, progress }

/-- Like `editLink`, but computes the edit by running `mkEdit` when the link is clicked:
`EditLinkData.newLazy` followed by `EditLinkData.widget`, whose arguments it takes. If `codeAction?`
is given, the edit is also offered as a code action, which computes it when chosen (see
`EditLinkData.codeAction` and `codeActionEdit`). -/
def lazyEditLink (mkEdit : CoreM CheckableWorkspaceEdit) (display : EditLinkDisplay)
    (icon : Option String := none) (hoverText := "Apply edit")
    (editorLabel? : Option String := none) (notAppliedHint? : Option String := none)
    (reveal : RevealLocation := .firstEdit) (confirmCfg : ConfirmConfig := {})
    (codeAction? : Option EditCodeAction := none) : CoreM MessageData := do
  let link ← EditLinkData.newLazy mkEdit editorLabel? notAppliedHint? reveal confirmCfg
  if let some { ref, title } := codeAction? then link.codeAction ref title
  link.widget display icon hoverText

end ImportGraph.Widget
