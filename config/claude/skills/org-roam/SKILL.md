---
name: org-roam
description: Read and write the user's org-roam notes with the ,roam helper — search by title/alias/tag, print a note, follow backlinks, add or append notes. Use whenever a question touches their personal notes, or when something learned is worth recording there, instead of grepping the notes directory or reading org-roam.db.
---

# Working with org-roam notes

`,roam` drives org-roam through the running Emacs, using org-roam's own node
accessors. 253 notes live in `$org-roam-directory`
(`/Users/lukas/My Drive/org/roam/`).

It is already on `PATH` as `,roam` (it lives in the dotfiles `bin/`, not in
this skill directory — there is no `bin/` here). Call it bare: `,roam cat foo`.
Never prepend anything to `PATH` first, and never invoke it by absolute path.

Prefer it over grepping the notes directory: it resolves aliases and tags,
knows the link graph, and reflects the live session rather than what has been
flushed to disk.

## Reading

```
,roam                      every node — title, #tags, id
,roam systemd              bare term searches title, alias and tag
,roam cat systemd-cred     the note's org source
,roam file systemd-cred    just the resolved path
,roam links zsh            backlinks in, and outbound links
,roam tags                 every tag with its node count
,roam open systemd-cred    visit it in the running Emacs
```

Terms resolve in order: exact id, exact title, then unique case-insensitive
substring. An ambiguous term lists the candidates and exits 1 — narrow it
rather than guessing which one was meant.

## Writing

```
,roam add "Some Title" --tags nix,gotcha --ref https://example.com --body "text"
echo "body" | ,roam add "Some Title"
,roam append systemd-cred --body "* Another heading"
,roam edit systemd-cred                     # $EDITOR, reindexed on exit
,roam rename systemd-cred --title "New"     # retitle, rename file to match
```

Notes are a working reference read mid-task, so put the actual URL, endpoint or
runnable command in them — a `#+begin_src sh` block with a real `curl` line, not
"goes with [[crt.sh]]". Verify a URL responds before recording it, and date the
check. Cross-links are extras, never the substance. When one is worth adding,
use the explicit id form `[[id:<uuid>][title]]`, taking the uuid from a `,roam
<term>` listing — bare title links `[[title]]` never reach the links table, so
`,roam links` cannot see them, even after a full `org-roam-db-sync`.

`add` prints the new id and path. Files are built to match the existing
convention — `:PROPERTIES:`/`:ID:`/optional `:ROAM_REFS:`/`:END:`, then
`#+title:`, then `#+filetags: :a:b:` — with the id from `org-id-new` and the
filename slug from `org-roam-node-slug`, so nothing here hardcodes the capture
template.

Every write reindexes via `org-roam-db-update-file`, so a new note is
searchable immediately and any clean buffer showing the file is reverted.

No verb replaces a note wholesale, and `edit` blocks on an interactive
`$EDITOR`. To rewrite a whole note non-interactively, point `EDITOR` at a
command that takes the file as its last argument — `edit` runs it as
`sh -c '$EDITOR "$1"'`, so baked-in arguments work:

```
EDITOR="cp /path/to/new.org" ,roam edit systemd-cred
```

That keeps the dirty-buffer check and the reindex. Copy the original aside
first; there is no undo.

There is deliberately no delete verb. Removing notes stays a manual act in
Emacs.

## Gotchas

A running Emacs server is required; `,roam` says so and exits 1 when it is
missing. There is no headless fallback — `doomscript` runs a minimal Doom CLI
environment with org-roam absent from the load-path, so `(require 'org-roam)`
fails there.

**Never read `org-roam.db` directly.** It lags the live session (246 rows on
disk against 253 nodes in Emacs, when last checked), and every value is stored
as an emacsql S-expression, so titles carry literal quotes:
`"systemd-credentials"`. Ask the running Emacs instead. A second database at
`~/org/roam/org-roam.db` is a 2021 relic on an incompatible schema — ignore it.

Writes refuse when Emacs has unsaved changes to the target file, rather than
writing underneath a dirty buffer. `add` refuses a title that already exists
and names the existing id; `--force` overrides.

Note paths contain spaces — `~/org` symlinks to Google Drive and the notes
resolve under `/Users/lukas/My Drive/org/roam/`. Quote every path taken from
`,roam file`.

If the index ever looks out of step with the files, a forced full sync repairs
it — `emacsclient -e '(org-roam-db-sync t)'`. The `t` is what does the work;
without it the call returns `t` and changes nothing.

Editing `#+title:` by hand leaves the filename behind. Retitle with
`,roam rename TERM --title NEW`, or run `,roam rename TERM` after an edit: it
keeps the timestamp prefix, rebuilds the slug with `org-roam-node-slug`, and
moves any open buffer and the index entry along with the file.
