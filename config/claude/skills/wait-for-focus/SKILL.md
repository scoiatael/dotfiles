---
name: wait-for-focus
description: Hold back a window, prompt or app that needs the user's attention until they are looking at this Claude pane, with ,wait-for-focus, which posts a notification when they are elsewhere; clicking it jumps to the pane. Use whenever a command you run opens a GUI window for the user to act on (Gram, a browser page, a preview, an approval) or when writing a helper that does, so nothing pops up over what they are doing.
---

# Opening windows only when the user is looking

`,wait-for-focus` (`packages/wait-for-focus` in ~/dotfiles) blocks until WezTerm
is the frontmost app and this Claude pane is the one in front. If the user is
elsewhere, it posts a notification first; clicking it focuses the pane. Outside WezTerm it returns at once.

`,gram-review` and `gram-approve` already call it; don't wrap them again.

## Steps

1. Wrap the command that opens the window, and run it with `run_in_background`:

   ```
   ,wait-for-focus --title "Preview ready" --body "Switch to Claude to open it" -- open http://localhost:3000
   ,wait-for-focus --title "Diagram ready" -- gram -n -w /path/to/diagram.md
   ```

   The command's exit status is passed through. Without `-- CMD` it only waits,
   for a script that opens several windows after it.
2. Tell the user in one line what is waiting for them. Switching to the Claude
   pane opens it.

## In a helper

Call it right before the window opens, after all slow preparation, and skip it
when it is not on PATH (as in a Nix build's tests):

```clojure
(when (fs/which ",wait-for-focus")
  (p/shell ",wait-for-focus" "--title" "Review ready" "--body" "switch to Claude to open it"))
```

Keep the title to a few words; the body says what opens and where.
