# Trying out `editLink`

These steps check by hand, in VS Code, that links made with `editLink` apply their edits and report
what happened. Each heading below names a demo in [`EditLink.lean`](EditLink.lean).

## Setup

1. Open `ImportGraphTest/Demo/EditLink.lean` in VS Code, with the infoview open.
2. Comment out the line `set_option demo.noisy false`. The demos now show their links, instead of
   only being tested.

To see a demo's link, put the cursor on the `run_cmd` below its heading. Clicking a link often opens
another file; go back to `EditLink.lean` afterwards.

The demos only change files in `.lake/demo/`, except for one which appends to `EditLink.lean`
itself. To start over, close those files without saving, undo any appended comments, and run
"Lean 4: Server: Restart File". This resets the files and the links.

## Applying an edit

### Create a file

3. Click the link. Its icon turns into a check mark, and `created.txt` opens, containing "created".

### Never overwrite a file

`occupied.txt` already exists.

4. Click the link. It warns "`occupied.txt` already exists.", with no way to apply the edit anyway.

### Insert into another file

5. Click the link. `other.txt` opens, with "inserted" as its first line.
6. Click the link again. It asks "This edit has already been applied."
7. Click `[cancel]`. The check mark comes back, and nothing is inserted.
8. Click the link, and then `[apply anyway]`. The line is inserted a second time.
9. Move the cursor to another demo and back. The link still has its check mark.

### Apply again without asking

10. Click the link twice. The line is inserted twice, and the link does not ask.

### Edit the current file

11. Click the link. A comment is added at the end of `EditLink.lean`, and the cursor moves to it.
12. Go back to the demo. The link still has its check mark.

### Edit using `changes?`

This edit uses the older of the two ways to describe a `WorkspaceEdit`.

13. Click the text of the link. "inserted" is added to `changes.txt` once.
14. Click the icon to the left of the link, and then `[apply anyway]`. VS Code previews the edit.
15. Apply the edit from the preview. The line is inserted once more.

## Where the cursor goes

### To a given location

16. Click the link. `revealed.txt` opens, with "second" selected on its second line.

### Nowhere

17. Click the link. "inserted" is added to both `one.txt` and `two.txt`, and you end up back in
    `EditLink.lean`.

## How the link looks

### Icons

18. Look at the icons, without clicking. In order, they stand for creating a file, deleting one,
    renaming one, changing one, and changing several. The last is a beaker, chosen by the demo.

### Only an icon

19. Hover over the icon. It says "Create icon.txt".
20. Click the icon. It turns into a check mark, and `icon.txt` opens.

### Only text

21. Click the link, which has no icon. A check mark appears before the text, and `text.txt` opens.

## Confirming in the editor preview

### An edit which must be confirmed

22. Click the link. VS Code previews the edit instead of applying it.
23. In the preview, hover over the inserted line. It says "The label - the description".
24. Discard the edit. The link warns "The edit was not applied."
25. Click the link again, and apply the edit from the preview. The link gets a check mark.

### A separate button

26. Hover over the icon to the left of the link. It says "Review and apply in editor preview".
27. Click that icon. VS Code previews the edit.
28. Discard the edit. The link warns "The edit was not applied."
29. Click the text of the link. The edit is applied, without a preview.

### A button with text

30. Click "(review)", to the right of the link. VS Code previews the edit.
31. In the preview, hover over the inserted line. It says "A label for the preview".
32. Discard the edit.

### Two labels

33. Click the link. VS Code previews the edit.
34. In the preview, choose "Group Changes By Type". The changes are listed under "First label" and
    "Second label".
35. Discard the edit.

### Two links to the same edit

36. Click the icon to the left of the first link. VS Code previews the edit.
37. With the preview still open, click "(the same edit)". It warns "This edit is already being
    handled in the editor preview."
38. Apply the edit from the preview. The first link gets a check mark.
39. Click "(the same edit)". It asks "This edit has already been applied."
