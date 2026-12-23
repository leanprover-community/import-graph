# Trying out `lazyEditLink`

These steps check by hand, in VS Code, that links made with `lazyEditLink` compute their edits when
they are clicked, and that this can be cancelled. Each heading below names a demo in
[`LazyEditLink.lean`](LazyEditLink.lean).

## Setup

1. Open `ImportGraphTest/Demo/LazyEditLink.lean` in VS Code, with the infoview open.
2. Comment out the line `set_option demo.noisy false`. The demos now show their links, instead of
   only being tested.

To see a demo's link, put the cursor on the `run_cmd` below its heading. Clicking a link often opens
another file; go back to `LazyEditLink.lean` afterwards.

The demos only change files in `.lake/demo/`, except for the last one, which appends to
`LazyEditLink.lean` itself. To start over, close those files without saving, undo any appended
comments, and run "Lean 4: Server: Restart File". This resets the files and the links.

## Computing the edit when the link is clicked

### Read a file

`three.txt` had one line when the link was made, and has three now.

3. Click the link. `count.txt` opens, with "3 lines" as its first line.

### Fail

4. Click the link. It shows the error "Could not compute the edit: this demo always fails".

## Cancelling the computation

### A slow computation

This edit takes about five seconds to compute.

5. Click the link. Its icon turns into a spinner, and `[cancel]` appears after a moment.
6. Click `[cancel]`. The link soon looks as it did at first, and `slow.txt` is not created.
7. Click the link and wait. The link gets a check mark, and `slow.txt` opens.

### A computation which cannot be interrupted

This edit also takes about five seconds to compute, but does not notice being cancelled.

8. Click the link, and then `[cancel]`. "Cancelling... [stop waiting]" appears after a moment.
9. Wait. Once the five seconds are up, the link looks as it did at first, and `stuck.txt` is not
   created.
10. Click the link, then `[cancel]`, and then `[stop waiting]`. The link looks as it did at first at
    once.

## Also computing the edit when the link is made

These edits say how many times they have been computed. The first time is when the link is made
(`computeNow`), so the links already have the icon for changing one file.

### Nothing changed

11. Click the link. `unchanged.txt` opens, with "computation 1" as its first line: the edit was not
    computed again.

### A dependency changed

A file which this edit depends on has changed since the link was made.

12. Click the link. `recomputed.txt` opens, with "computation 2" as its first line: the edit was
    computed again.

## As a quick fix

### Compute the edit when the quick fix is chosen

13. Press `Cmd+.` (`Ctrl+.` on Windows and Linux) and choose "Append a comment (quick fix)". The
    comment "computation 1" is added at the end of the file.
14. Go back to the demo and click the link. It asks "This edit has already been requested as a code
    action."
15. Click `[apply anyway]`. A comment with a higher number is added at the end of the file, after the
    first.
