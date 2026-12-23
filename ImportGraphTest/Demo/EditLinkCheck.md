# Trying out the checks of edit links

These steps check by hand, in VS Code, that a link made with `editLink` asks before applying its
edit if the files the edit depends on have changed since the link was made, or may have unsaved
changes. Each heading below names a demo in [`EditLinkCheck.lean`](EditLinkCheck.lean).

## Setup

1. Open `ImportGraphTest/Demo/EditLinkCheck.lean` in VS Code, with the infoview open.
2. Comment out the line `set_option demo.noisy false`. The demos now show their links, instead of
   only being tested.

To see a demo's link, put the cursor on the `run_cmd` below its heading. Clicking a link often opens
another file; go back to `EditLinkCheck.lean` afterwards.

The demos only change files in `.lake/demo/`, except for one which appends to `EditLinkCheck.lean`
itself. To start over, close those files without saving, undo any appended comments, and run
"Lean 4: Server: Restart File". This resets the files and the links.

## Files which changed after the link was made

The first four demos have already changed, created or deleted the file after making the link.

### The edited line changed

3. Click the link. It asks "`changed.txt` has changed in line 2 since this link was made."
4. Click `[cancel]`. The link looks as it did at first, and nothing is changed.
5. Click the link, and then `[apply anyway]`. `changed.txt` opens, with "replaced" as its second
   line.

### Another line changed

The third line of `elsewhere.txt` changed, but the edit replaces the second.

6. Click the link. The edit is applied without asking.

### The file was created

7. Click the link. It asks "`created.txt` has been created since this link was made."

### The file was deleted

8. Click the link. It asks "`deleted.txt` has been deleted since this link was made."

### The end of the current file changed

Both links append to the end of the file as it was when they were made.

9. Click "Append a comment". The comment is added without asking.
10. Go back to the demo and click "Append another comment". It asks "`EditLinkCheck.lean` has changed
    in line … since this link was made.", giving the line where the file used to end.

## Files which may have unsaved changes

### The edited file

Lean only sees the files on disk, and so cannot tell whether an editor has unsaved changes to them.

11. Click the link. It asks "This edit ignores any unsaved changes to `unsaved.txt`."
12. Click `[apply anyway]`. `unsaved.txt` opens, with "replaced" as its second line.

## Files which the edit only relies on

### An extra dependency changed

The edit inserts into `target.txt` a line which was copied from `source.txt`, and says that it
depends on all of `source.txt` (`extraDependencies`).

13. Click the link. It asks "`source.txt` has changed since this link was made. This edit ignores any
    unsaved changes to `source.txt`."

## Choosing when to ask

### Never ask

The second line of `unchecked.txt` changed, but the link is told not to ask about anything
(`confirmCfg`).

14. Click the link twice. The edit is applied each time without asking.

### Leave it to the editor preview

The second line of `previewed.txt` changed.

15. Click the text of the link. It asks "`previewed.txt` has changed in line 2 since this link was
    made. This edit ignores any unsaved changes to `previewed.txt`."
16. Click `[cancel]`.
17. Click the icon to the left of the link. VS Code previews the edit at once, since the preview
    shows the changed line.
18. Discard the edit.
