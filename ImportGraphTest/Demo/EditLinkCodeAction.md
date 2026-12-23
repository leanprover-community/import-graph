# Trying out edit links which are also code actions

These steps check by hand, in VS Code, that the edit of a link made with `editLink` can also be
chosen as a quick fix (`codeAction?`), and that the link and the quick fix know about each other.
Each heading below names a demo in [`EditLinkCodeAction.lean`](EditLinkCodeAction.lean).

## Setup

1. Open `ImportGraphTest/Demo/EditLinkCodeAction.lean` in VS Code, with the infoview open.
2. Comment out the line `set_option demo.noisy false`. The demos now show their links, instead of
   only being tested.

To see a demo's link, put the cursor on the `run_cmd` below its heading. To see its quick fix, press
`Cmd+.` (`Ctrl+.` on Windows and Linux) there.

Most of the demos append a comment to `EditLinkCodeAction.lean` itself, which moves nothing above
it. The last one changes a file in `.lake/demo/`. To start over, close that file without saving,
undo the appended comments, and run "Lean 4: Server: Restart File".

## Applying an edit as a quick fix

### Choose the quick fix

3. Choose the quick fix "Append a comment (quick fix)". A comment is added at the end of the file.
4. Move the cursor to another demo and back. The link has a check mark.
5. Hover over the link. It says "Edit requested as code action".
6. Choose the quick fix again. VS Code previews the edit instead of applying it.
7. In the preview, hover over the inserted line. It says "Append a comment (quick fix) - This edit
   has already been requested as a code action."
8. Discard the edit.

### Choose the quick fix, then click the link

9. Choose the quick fix "Append another comment (quick fix)". A comment is added at the end of the
   file.
10. Go back to the demo and click the link. It asks "This edit has already been requested as a code
    action."
11. Click `[apply anyway]`. The comment is added again.

### Click the link, then choose the quick fix

12. Click the link. A comment is added at the end of the file, and the cursor moves to it.
13. Go back to the demo and choose the quick fix "Append one more comment (quick fix)". VS Code
    previews the edit.
14. In the preview, hover over the inserted line. It says "Append one more comment (quick fix) -
    This edit has already been applied."
15. Discard the edit.

## Edits which cannot be quick fixes yet

### Edit another file

Until [lean4#17154](https://github.com/leanprover/lean4/pull/17154) is available here, VS Code would
reject this edit as a quick fix.

16. Choose the quick fix "Insert into other.txt (quick fix)". A notification says that the edit
    cannot be applied as a code action, and to click its link instead. Nothing is changed.
17. Click the link. `other.txt` opens, with "inserted" as its first line.
