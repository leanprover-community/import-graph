module

public meta import ImportGraph.Widget.EditLink.Check
public meta import ImportGraphTest.Lean.Lsp.WorkspaceEdit
public meta import Lean.Elab.Command

open ImportGraph Widget Lean Server Lsp Elab Command

/-!
The tests which read or write files do so with `run_cmd`, in a temporary directory.
-/

/-! ## Guessing why an edit was not applied -/

/-- The document with URI `uri` and text `text`, as the server sees it. -/
meta def docAt (uri : DocumentUri) (text : String := "") : DocumentMeta :=
  { (default : DocumentMeta) with uri, text := FileMap.ofString text }

/-- A current document which none of the edits below touch, unless they say so. -/
meta def elsewhere : DocumentMeta :=
  docAt "file:///nonexistent/Elsewhere.lean"

/-- info: `Check.lean` already exists. -/
#guard_msgs in run_cmd do
  let path ← IO.FS.realPath (← getFileName)
  let existing ← alreadyExistingCreatedFiles (.createFile (System.Uri.pathToUri path) "")
  logInfo (alreadyExistingFilesMessage existing)

/-- info: some "The edit was not applied." -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere confirmedCreate

/-- info: none -/
#guard_msgs in #eval guessNotAppliedReason? elsewhere (.createFile "file:///nonexistent/a.txt" "")

-- An edit to the text of the current document which was not applied was out of date.
/-- info: some "`Elsewhere.lean` changed in the editor while the edit was being applied." -/
#guard_msgs in #eval
  guessNotAppliedReason? elsewhere
    (.insertTextAt "file:///nonexistent/Elsewhere.lean" ⟨0, 0⟩ "x")

-- A document without a `file://` URI is recognized by its URI.
/-- info: some "`untitled:Untitled-1` changed in the editor while the edit was being applied." -/
#guard_msgs in #eval
  guessNotAppliedReason? (docAt "untitled:Untitled-1")
    (.insertTextAt "untitled:Untitled-1" ⟨0, 0⟩ "x")

/-! ## Files whose unsaved changes cannot be seen

One case for each case of `diskTextDependencies`'s documentation, in order. -/

/-- An edit inserting a line at line `line` of the file at `uri`. -/
meta def insertLineAt (uri : DocumentUri) (line : Nat) : WorkspaceEdit :=
  .insertTextAt uri ⟨line, 0⟩ "inserted\n"

/-- An edit creating the file at `uri` with options `options`. -/
meta def createWith (uri : DocumentUri) (options : CreateFile.Options) : WorkspaceEdit :=
  { documentChanges? := some #[.create { uri, options? := options }] }

-- Edits to text, or `extraDependencies` text, beyond the start.
/-- info: #["file:///a.txt"] -/
#guard_msgs in #eval diskTextDependencies elsewhere (insertLineAt "file:///a.txt" 1)

/-- info: #["file:///a.txt"] -/
#guard_msgs in #eval
  diskTextDependencies elsewhere { extraDependencies := #[("file:///a.txt", .upTo ⟨1, 0⟩)] }

-- Insertions at the start, and `extraDependencies` only the start.
/-- info: #[] -/
#guard_msgs in #eval diskTextDependencies elsewhere (insertLineAt "file:///a.txt" 0)

/-- info: #[] -/
#guard_msgs in #eval
  diskTextDependencies elsewhere { extraDependencies := #[("file:///a.txt", .upTo ⟨0, 0⟩)] }

-- Creating a file, then editing it.
/-- info: #[] -/
#guard_msgs in #eval
  diskTextDependencies elsewhere
    (WorkspaceEdit.createFile "file:///a.txt" "" ++ insertLineAt "file:///a.txt" 1)

/-- info: #[] -/
#guard_msgs in #eval diskTextDependencies elsewhere
  (createWith "file:///a.txt" { overwrite := true, ignoreIfExists := true } ++
    insertLineAt "file:///a.txt" 1)

-- Creating a file unless it exists, then editing it.
/-- info: #["file:///a.txt"] -/
#guard_msgs in #eval diskTextDependencies elsewhere
  (createWith "file:///a.txt" { ignoreIfExists := true } ++ insertLineAt "file:///a.txt" 1)

-- Renaming a file, then editing it under its new name.
/-- info: #["file:///b.txt"] -/
#guard_msgs in #eval diskTextDependencies elsewhere
  (({ documentChanges? := some #[
      .rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" }] } : WorkspaceEdit) ++
    insertLineAt "file:///b.txt" 1)

-- Renaming or deleting a file without editing its text.
/-- info: #[] -/
#guard_msgs in #eval diskTextDependencies elsewhere
  { documentChanges? := some #[.rename { oldUri := "file:///a.txt", newUri := "file:///b.txt" },
      .delete { uri := "file:///c.txt" }] }

-- A document without a `file://` URI.
/-- info: #["untitled:Untitled-2"] -/
#guard_msgs in #eval diskTextDependencies elsewhere (insertLineAt "untitled:Untitled-2" 1)

-- Never the current document, whatever URI names it.
/-- info: #[] -/
#guard_msgs in #eval
  diskTextDependencies (docAt "file:///a.txt") (insertLineAt "file:///a%2Etxt" 1)

-- A file named by several URIs appears once.
/-- info: #["file:///a.txt"] -/
#guard_msgs in #eval
  diskTextDependencies elsewhere
    (insertLineAt "file:///a.txt" 1 ++ insertLineAt "file:///a%2Etxt" 2)

/-! ## Changes since a link was made -/

/-- Runs `k` in a new temporary directory with just a file `old.txt` in it, which is removed
afterwards. -/
meta def withScratchDir (k : System.FilePath → CommandElabM Unit) : CommandElabM Unit :=
  IO.FS.withTempDir fun dir => do
    IO.FS.writeFile (dir / "old.txt") "old\n"
    k dir

/-- `Doc.lean` in `dir`, as the current document with text `text`. -/
meta def docWith (text : String) (dir : System.FilePath) : DocumentMeta :=
  docAt (System.Uri.pathToUri (dir / "Doc.lean")) text

/-- In a scratch directory `dir` (see `withScratchDir`), runs `setup dir`, takes a baseline for
`edit dir`, depending
also on `extra dir`, with `before` as the text of the current document `Doc.lean`, runs
`change dir`, and logs how what the edit depends on has changed, with `after` as the text of the
current document, as messages: all of them, or, if `editorConfirms`, those which the editor's
preview of the edit does not show. -/
meta def changeReasons (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ()) (before after : String := "")
    (extra : System.FilePath → Array (DocumentUri × FileRegion) := fun _ => #[])
    (editorConfirms := false) (setup : System.FilePath → IO Unit := fun _ => pure ()) :
    CommandElabM Unit := withScratchDir fun dir => do
  setup dir
  let edit : CheckableWorkspaceEdit :=
    { toWorkspaceEdit := edit dir, extraDependencies := extra dir }
  let baseline ← Baseline.take (FileMap.ofString before) edit
  change dir
  let doc := docWith after dir
  let concerns : Concerns := { dependencyChanges := ← baseline.changes doc edit }
  let concerns := if editorConfirms then concerns.notShownInPreview edit else concerns
  logInfo (repr (concerns.dependencyChanges.map (·.message)))

/-- An edit replacing the first line of the file at `uri`. -/
meta def replaceFirstLineAt (uri : DocumentUri) : WorkspaceEdit where
  documentChanges? := some #[.edit {
    textDocument := { uri, version? := none }
    edits := #[{ range := ⟨⟨0, 0⟩, ⟨1, 0⟩⟩, newText := "replaced\n" }] }]

/-- An edit replacing the first line of `file` in `dir`. -/
meta def replaceFirstLine (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  replaceFirstLineAt (System.Uri.pathToUri (dir / file))

/-- An edit replacing the second line of `file` in `dir`. -/
meta def replaceSecondLine (file : String) (dir : System.FilePath) : WorkspaceEdit where
  documentChanges? := some #[.edit {
    textDocument := { uri := System.Uri.pathToUri (dir / file), version? := none }
    edits := #[{ range := ⟨⟨1, 0⟩, ⟨2, 0⟩⟩, newText := "replaced\n" }] }]

/-- An edit inserting a line at the start of `file` in `dir`. -/
meta def insertInto (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .insertTextAt (System.Uri.pathToUri (dir / file)) ⟨0, 0⟩ "inserted\n"

/-- info: #[] -/
#guard_msgs in run_cmd changeReasons (replaceFirstLine "old.txt")

-- Rewriting a file with the same contents does not count as a change.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "old\n"

-- Nor does changing its line endings.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "old\r\n"

/-- info: #["`old.txt` has changed in line 1 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "new\n"

-- An edit depends only on the lines it changes.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "old\nappended\n"

-- A change to other lines which keeps the lines above as many does not count.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceSecondLine "old.txt")
    (setup := fun dir => IO.FS.writeFile (dir / "old.txt") "first\nsecond\n")
    fun dir => IO.FS.writeFile (dir / "old.txt") "FIRST\nsecond\nappended\n"

-- But a line added above does: the edit's line has moved.
/-- info: #["`old.txt` has changed in line 2 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceSecondLine "old.txt")
    (setup := fun dir => IO.FS.writeFile (dir / "old.txt") "first\nsecond\n")
    fun dir => IO.FS.writeFile (dir / "old.txt") "added\nfirst\nsecond\n"

-- Only the regions which changed are named.
/-- info: #["`old.txt` has changed in line 3 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), ⟨⟨2, 0⟩, some ⟨3, 0⟩⟩)])
    (setup := fun dir => IO.FS.writeFile (dir / "old.txt") "a\nb\nc\n")
    fun dir => IO.FS.writeFile (dir / "old.txt") "a\nb\nC\n"

/-- info: #["`Doc.lean` has changed in line 3 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "Doc.lean") (before := "a\nb\nc\n") (after := "a\nb\nC\n")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "Doc.lean"), ⟨⟨2, 0⟩, some ⟨3, 0⟩⟩)])

-- An insertion at the start of a file depends only on whether the file exists.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: #["`old.txt` has been deleted since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt") fun dir =>
    IO.FS.removeFile (dir / "old.txt")

/-- info: #["`new.txt` has been created since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "new.txt") fun dir =>
    IO.FS.writeFile (dir / "new.txt") "new\n"

-- Renaming or deleting a file depends on all of it.
/-- info: #["`old.txt` has changed since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons
    (fun dir => { documentChanges? := some #[
      .delete { uri := System.Uri.pathToUri (dir / "old.txt") }] })
    fun dir => IO.FS.writeFile (dir / "old.txt") "old\nappended\n"

-- Creating a file depends on nothing: that it exists is refused when the link is clicked, and that
-- it existed when the link was made does not matter.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons
    (fun dir => WorkspaceEdit.createFile (System.Uri.pathToUri (dir / "old.txt")) "created\n")
    fun dir => IO.FS.removeFile (dir / "old.txt")

-- The edit's caller can say what else it depends on, e.g. text after an insertion.
/-- info: #["`old.txt` has changed in line 1 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨1, 0⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "new\n"

-- A position within a line depends only on the text before it.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨0, 2⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "olX\n"

/-- info: #["`old.txt` has changed in line 1 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨0, 2⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "Xld\n"

-- A position past the end of the file depends on all of it.
/-- info: #["`old.txt` has changed in lines 1–6 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨5, 7⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "old\nappended\n"

-- A file depended on both for where the edit lands and otherwise has one change, to the union of
-- both.
/-- info: #["`old.txt` has changed in lines 1–5 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt")
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨5, 0⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "new\n"

-- If the editor asks for confirmation, its preview shows a change to the text the edit replaces.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") (editorConfirms := true) fun dir =>
    IO.FS.writeFile (dir / "old.txt") "new\n"

-- But not a change to what else the edit depends on.
/-- info: #["`old.txt` has changed in line 1 since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (insertInto "old.txt") (editorConfirms := true)
    (extra := fun dir => #[(System.Uri.pathToUri (dir / "old.txt"), .upTo ⟨1, 0⟩)])
    fun dir => IO.FS.writeFile (dir / "old.txt") "new\n"

-- Nor that a file whose text the edit changes has been deleted since.
/-- info: #["`old.txt` has been deleted since this link was made."] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "old.txt") (editorConfirms := true) fun dir =>
    IO.FS.removeFile (dir / "old.txt")

-- Files without `file://` URIs are not in the snapshot.
/-- info: #[] -/
#guard_msgs in
run_cmd changeReasons (fun _ => .insertTextAt "untitled:Untitled-1" ⟨0, 0⟩ "")

-- The current document is checked by its text: here, it has no file.
/-- info: #[] -/
#guard_msgs in
run_cmd changeReasons (replaceFirstLine "Doc.lean") (before := "a\n") (after := "a\n")

/-- info: #["`Doc.lean` has changed in line 1 since this link was made."] -/
#guard_msgs in
run_cmd changeReasons (replaceFirstLine "Doc.lean") (before := "a\n") (after := "b\n")

-- Its file on disk does not count.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (replaceFirstLine "Doc.lean") (before := "a\n") (after := "a\n")
    fun dir => IO.FS.writeFile (dir / "Doc.lean") "on disk\n"

-- Whatever URI the edit names it by.
/-- info: #[] -/
#guard_msgs in run_cmd
  changeReasons (before := "a\n") (after := "a\n")
    (fun dir => replaceFirstLineAt ((System.Uri.pathToUri (dir / "Doc.lean")).replace "." "%2E"))
    fun dir => IO.FS.writeFile (dir / "Doc.lean") "on disk\n"

-- A document without a `file://` URI is checked by its text too.
/--
info: #[{ uri := "untitled:Untitled-1",
    kind := ImportGraph.Widget.DependencyChangeKind.changed
              #[{ start := { line := 0, character := 0 }, stop? := some { line := 1, character := 0 } }] }]
-/
#guard_msgs in run_cmd do
  let changes ← ({ currentFileMap := FileMap.ofString "a\n" } : Baseline).changes
    (docAt "untitled:Untitled-1" "b\n") (replaceFirstLineAt "untitled:Untitled-1")
  logInfo (repr changes)

/-! ## File regions -/

-- A region is read at the same positions in any text, past the end of which is the end.
/-- info: #["b\n", "d\ne\n", "a\nb\nc\nd\ne\n", "", "c\nd\ne\n"] -/
#guard_msgs in #eval
  let text := FileMap.ofString "a\nb\nc\nd\ne\n"
  #[⟨⟨1, 0⟩, some ⟨2, 0⟩⟩, ⟨⟨3, 0⟩, none⟩, .upTo ⟨9, 0⟩, ⟨⟨3, 4⟩, some ⟨3, 4⟩⟩,
    (⟨⟨2, 0⟩, some ⟨7, 0⟩⟩ : FileRegion)].map (·.slice text |>.copy)

-- A range is the region between its positions.
/--
info: { start := { line := 1, character := 0 }, stop? := some { line := 2, character := 3 } }
-/
#guard_msgs in #eval ((⟨⟨1, 0⟩, ⟨2, 3⟩⟩ : Lsp.Range) : FileRegion)

-- Messages name the lines of the regions which changed, merged where they overlap or follow each
-- other.
/--
info: #["`a.txt` has changed since this link was made.", "`a.txt` has changed in lines 3–5 since this link was made.",
  "`a.txt` has changed in line 3 since this link was made.",
  "`a.txt` has changed in lines 3, 7–9 and 11 onwards since this link was made.",
  "`a.txt` has changed in lines 2–6 since this link was made."]
-/
#guard_msgs in #eval #[
    #[.whole, ⟨⟨1, 0⟩, some ⟨2, 0⟩⟩],
    #[⟨⟨2, 0⟩, some ⟨5, 0⟩⟩],
    #[⟨⟨2, 1⟩, some ⟨2, 4⟩⟩],
    #[⟨⟨10, 3⟩, none⟩, ⟨⟨6, 0⟩, some ⟨9, 0⟩⟩, ⟨⟨2, 1⟩, some ⟨2, 4⟩⟩, ⟨⟨7, 0⟩, some ⟨8, 0⟩⟩],
    #[⟨⟨1, 0⟩, some ⟨3, 0⟩⟩, ⟨⟨3, 0⟩, some ⟨5, 2⟩⟩, ⟨⟨9, 0⟩, some ⟨9, 0⟩⟩]].map fun regions =>
  DependencyChange.message { uri := "file:///a.txt", kind := .changed regions }

/-! ## What an edit depends on -/

/-- An edit replacing the character at `line` and `character` with nothing. -/
meta def deleteAt (line character : Nat) : TextEdit :=
  { range := ⟨⟨line, character⟩, ⟨line, character + 1⟩⟩, newText := "" }

-- The range which each of the edits of a `TextDocumentEdit` replaces, or the line of an insertion.
/--
info: Std.TreeMap.ofList [("file:///a.txt",
  #[{ toFileRegion := { start := { line := 3, character := 0 }, stop? := some { line := 3, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit },
    { toFileRegion := { start := { line := 7, character := 2 }, stop? := some { line := 7, character := 3 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit },
    { toFileRegion := { start := { line := 9, character := 0 }, stop? := some { line := 10, character := 0 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit }])]
-/
#guard_msgs in #eval editDependencies { documentChanges? := some #[
  .edit {
    textDocument := { uri := "file:///a.txt" }
    edits := #[deleteAt 3 0, deleteAt 7 2, { range := ⟨⟨9, 4⟩, ⟨9, 4⟩⟩, newText := "x" }] }] }

-- The text edits to a file in several `TextDocumentEdit`s are taken together.
/--
info: Std.TreeMap.ofList [("file:///a.txt",
  #[{ toFileRegion := { start := { line := 3, character := 0 }, stop? := some { line := 3, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit },
    { toFileRegion := { start := { line := 1, character := 0 }, stop? := some { line := 1, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit }])]
-/
#guard_msgs in #eval editDependencies { documentChanges? := some #[
  .edit { textDocument := { uri := "file:///a.txt" }, edits := #[deleteAt 3 0] },
  .edit { textDocument := { uri := "file:///a.txt" }, edits := #[deleteAt 1 0] }] }

-- Together with what the caller says.
/--
info: Std.TreeMap.ofList [("file:///a.txt",
  #[{ toFileRegion := { start := { line := 0, character := 0 }, stop? := some { line := 5, character := 0 } },
      reason := ImportGraph.Widget.DependenceReason.extra },
    { toFileRegion := { start := { line := 3, character := 0 }, stop? := some { line := 3, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit }]),
 ("file:///b.txt",
  #[{ toFileRegion := { start := { line := 0, character := 0 }, stop? := some { line := 0, character := 0 } },
      reason := ImportGraph.Widget.DependenceReason.extra }])]
-/
#guard_msgs in #eval editDependencies {
  documentChanges? := some #[
    .edit { textDocument := { uri := "file:///a.txt" }, edits := #[deleteAt 3 0] }]
  extraDependencies := #[("file:///a.txt", .upTo ⟨5, 0⟩), ("file:///b.txt", .upTo ⟨0, 0⟩)] }

-- A file named by several URIs has one entry, under its normalized URI.
/--
info: Std.TreeMap.ofList [("file:///a.txt",
  #[{ toFileRegion := { start := { line := 0, character := 0 }, stop? := some { line := 5, character := 0 } },
      reason := ImportGraph.Widget.DependenceReason.extra },
    { toFileRegion := { start := { line := 3, character := 0 }, stop? := some { line := 3, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit }])]
-/
#guard_msgs in #eval editDependencies {
  documentChanges? := some #[
    .edit { textDocument := { uri := "file:///a%2Etxt" }, edits := #[deleteAt 3 0] }]
  extraDependencies := #[("file:///a.txt", .upTo ⟨5, 0⟩)] }

-- Each region with why the edit depends on it.
/--
info: Std.TreeMap.ofList [("file:///a.txt",
  #[{ toFileRegion := { start := { line := 0, character := 0 }, stop? := some { line := 5, character := 0 } },
      reason := ImportGraph.Widget.DependenceReason.extra },
    { toFileRegion := { start := { line := 3, character := 0 }, stop? := some { line := 3, character := 1 } },
      reason := ImportGraph.Widget.DependenceReason.textEdit }]),
 ("file:///b.txt",
  #[{ toFileRegion := { start := { line := 0, character := 0 }, stop? := none },
      reason := ImportGraph.Widget.DependenceReason.resourceEdit }])]
-/
#guard_msgs in #eval
  let edit : CheckableWorkspaceEdit := {
    documentChanges? := some #[
      .edit { textDocument := { uri := "file:///a.txt" }, edits := #[deleteAt 3 0] },
      .delete { uri := "file:///b.txt" }]
    extraDependencies := #[("file:///a.txt", .upTo ⟨5, 0⟩)] }
  editDependencies edit

/-! ## Unsaved changes -/

/-- Logs the files among `old.txt` and `new.txt` in a scratch directory (see `withScratchDir`) which
exist on disk and have not received text after `change`, counting `new.txt`, which does not exist
before, if it is empty. -/
meta def notReceivingTextAfter (change : System.FilePath → IO Unit) : CommandElabM Unit :=
    withScratchDir fun dir => do
  let snapshot ← DiskRecord.take <| Std.TreeMap.ofList <|
    ["old.txt", "new.txt"].map fun (file : String) =>
      (System.Uri.pathToUri (dir / file), #[FileRegion.whole])
  change dir
  let files := (← snapshot.filesNotReceivingText).filterMap fun uri =>
    (System.Uri.fileUriToPath? uri).bind (·.fileName)
  logInfo (repr files)

/-- info: #["old.txt"] -/
#guard_msgs in run_cmd notReceivingTextAfter fun _ => pure ()

/-- info: #[] -/
#guard_msgs in
run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "old.txt") "changed\n"

/-- info: #[] -/
#guard_msgs in run_cmd notReceivingTextAfter fun dir => IO.FS.removeFile (dir / "old.txt")

/-- info: #["new.txt", "old.txt"] -/
#guard_msgs in run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "new.txt") ""

/-- info: #["old.txt"] -/
#guard_msgs in
run_cmd notReceivingTextAfter fun dir => IO.FS.writeFile (dir / "new.txt") "created\n"

/-! ## Deciding whether to send an edit -/

/-- In a scratch directory `dir` (see `withScratchDir`), takes a baseline for `edit dir`, with
`Doc.lean` as the current document with text `doc`, runs `change dir`, prechecks the edit, and logs
whether it is refused, and otherwise what the user would be asked to confirm, as `confirmCfg`
selects, and, if `editorConfirms`, as the editor's preview of the edit does not show (see
`Concerns.notShownInPreview`). -/
meta def precheckAfter (edit : System.FilePath → WorkspaceEdit)
    (change : System.FilePath → IO Unit := fun _ => pure ()) (doc := "")
    (status : AppliedStatus := .notApplied) (confirmCfg : ConfirmConfig := {})
    (editorConfirms := false) : CommandElabM Unit := withScratchDir fun dir => do
  let baseline ← Baseline.take (FileMap.ofString doc) (edit dir)
  change dir
  logInfo <| match ← precheck vscodeCaps (docWith doc dir) (edit dir) baseline status with
    | .unsupported reason => s!"unsupported: {reason}"
    | .filesAlreadyExist files => s!"files already exist: {alreadyExistingFilesMessage files}"
    | .concerns found =>
      let toConfirm := found.filter confirmCfg
      let toConfirm := if editorConfirms then toConfirm.notShownInPreview (edit dir) else toConfirm
      if toConfirm.isEmpty then "nothing to ask" else s!"asks: {toConfirm.message}"

meta def createIn (file : String) (dir : System.FilePath) : WorkspaceEdit :=
  .createFile (System.Uri.pathToUri (dir / file)) "created\n"

/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckAfter (createIn "new.txt")

/--
info: asks: This edit ignores any unsaved changes to `old.txt`.
-/
#guard_msgs in run_cmd precheckAfter (replaceFirstLine "old.txt")

/-- info: nothing to ask -/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (confirmCfg := { ifDependsOnDiskText := false })

-- An insertion at the start of a file lands there, whatever unsaved changes the file has.
/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckAfter (insertInto "old.txt")

/--
info: asks: `old.txt` has changed in line 1 since this link was made. This edit ignores any unsaved changes to `old.txt`.
-/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") fun dir =>
    IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: asks: This edit has already been applied. -/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (status := .applied)
    (confirmCfg := { ifDependenciesChanged := false, ifDependsOnDiskText := false }) fun dir =>
      IO.FS.writeFile (dir / "old.txt") "new\n"

-- If the editor asks for confirmation, its preview shows how the files are, so only having been
-- applied is asked about.
/-- info: nothing to ask -/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (editorConfirms := true) fun dir =>
    IO.FS.writeFile (dir / "old.txt") "new\n"

/-- info: asks: This edit has already been applied. -/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (status := .applied)
    (editorConfirms := true) fun dir => IO.FS.writeFile (dir / "old.txt") "new\n"

-- An edit applied before needs confirmation to be applied again, first of all.
/--
info: asks: This edit has already been applied. `old.txt` has changed in line 1 since this link was made.
-/
#guard_msgs in run_cmd
  precheckAfter (replaceFirstLine "old.txt") (status := .applied)
    (confirmCfg := { ifDependsOnDiskText := false }) fun dir =>
      IO.FS.writeFile (dir / "old.txt") "new\n"

-- The server is not told whether the editor applied an edit chosen as a code action.
/-- info: asks: This edit has already been requested as a code action. -/
#guard_msgs in run_cmd precheckAfter (insertInto "old.txt") (status := .requestedAsCodeAction)

-- Nothing lets an edit overwrite a file.
/-- info: files already exist: `new.txt` already exists. -/
#guard_msgs in run_cmd
  precheckAfter (createIn "new.txt") fun dir =>
    IO.FS.writeFile (dir / "new.txt") "new\n"

-- Edits to the current document need no confirmation, unless it has changed.
/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckAfter (replaceFirstLine "Doc.lean") (doc := "a\n")

-- As LSP numbers them: `Created` is 1, `Changed` 2 and `Deleted` 3.
/-- info: #[1, 3, 2] -/
#guard_msgs in #eval #[DependencyChangeKind.created, .deleted, .changed .empty].map
  (toJson ·.toFileChangeType)

/-! ## Edits computed when the link is clicked -/

/-- In a scratch directory `dir` (see `withScratchDir`), prechecks `edit dir`, computed only when
the link is clicked against the current document as it was with text `before`, when it now has text
`after`, and logs what the user would be asked about. -/
meta def precheckDocument (edit : System.FilePath → WorkspaceEdit) (before after : String) :
    CommandElabM Unit := withScratchDir fun dir => do
  let found ← precheck vscodeCaps (docWith after dir) (edit dir)
    (some { currentFileMap := FileMap.ofString before }) (applied := .notApplied)
  logInfo <| match found with
    | .unsupported reason => s!"unsupported: {reason}"
    | .filesAlreadyExist files => s!"files already exist: {alreadyExistingFilesMessage files}"
    | .concerns found => if found.isEmpty then "nothing to ask" else s!"asks: {found.message}"

-- An edit which does not touch the current document does not depend on it.
/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckDocument (createIn "new.txt") "a\n" "b\n"

-- An edit replacing its first line depends only on that line.
/-- info: nothing to ask -/
#guard_msgs in run_cmd precheckDocument (replaceFirstLine "Doc.lean") "a\nb\n" "a\nchanged\n"

/-- info: asks: `Doc.lean` has changed in line 1 since this link was made. -/
#guard_msgs in run_cmd precheckDocument (replaceFirstLine "Doc.lean") "a\nb\n" "changed\nb\n"
