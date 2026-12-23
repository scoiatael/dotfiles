---
name: watch-work
description: Watch the user code in a working tree with ,watch-edits, comment on each saved change as it lands, work out the strategy behind it, and finish with a note of good practices to keep and things to improve, saved to org-roam with its sources. Use when the user asks you to watch, observe or shadow their work, follow along while they code, or review their process or habits rather than a finished diff.
---

# Watching the user work

`,watch-edits` polls a git working tree and writes a numbered snapshot of
`git diff HEAD` (plus untracked files) every time it changes, printing one line
per snapshot. Run it under Monitor and each save becomes an event you react to.

```
,watch-edits REPO OUT-DIR                    # poll every 15 s
,watch-edits --interval 5 REPO OUT-DIR
,watch-edits --exclude dist REPO OUT-DIR     # lockfiles and .agent-shell/ are always skipped
```

Output, one line per change; `+` marks untracked files:

```
snapshot 007 12:53:55 | src/a.ts +src/scripts/new.ts
```

## 1. Baseline, before arming the watcher

1. Read what is already there: `git log --oneline main..HEAD`, `git diff HEAD`,
   and the ticket named by the branch (Linear `get_issue`).
2. Look for a transcript of earlier sessions on the same work (for example
   `.agent-shell/transcripts/` in the repo, or `~/.local/state/agent-shell/`)
   and read the user's messages in it. That is where the reasoning so far is.
3. Write a short first read of the strategy for the user to correct.

## 2. Watching

1. Arm Monitor with `,watch-edits REPO <scratchpad>/snaps`, `timeout_ms`
   1800000. It expires after 30 minutes; re-arm on expiry, and numbering
   continues.
2. On each event, compare the new snapshot with the previous one
   (`diff <snaps>/006.diff <snaps>/007.diff`). Read the file itself when a
   change only makes sense in context.
3. Keep a running log in `<scratchpad>/observations.md`, one entry per
   snapshot: what changed, what it suggests, what to flag. The final note is
   written from this log, not from memory.
4. Reply in proportion to the change. A whitespace change or debug print gets
   one line. A bug gets the location, the cause and the fix.
5. A commit moves `HEAD`, so the next snapshots only show work after it. Note
   the commit (`git log -1`) in the log.

## 3. What a snapshot cannot tell you

- **What drove a change.** Most edits react to something you cannot see, such
  as a script run, a compiler error or a deprecation warning in the user's
  terminal. Don't credit a change to your own comment because it followed it.
  When the reason matters, ask "did a run show you something?", and ask the
  user to paste output that would explain a change.
- **Whether a change was deliberate.** Before calling something a regression
  (a deleted line, a reverted fix), check the surrounding edits and ask. In
  the first session a "regression" turned out to come from a changelog the
  user had just read.
- **Whether the tooling covers the file.** Before telling the user to run a
  check, confirm it applies to that file. In the first session
  `yarn typecheck` and prettier both excluded `src/scripts`, so "run
  typecheck" was empty advice.

## 4. Discipline while watching

- Raise each issue once. If the user keeps their choice, log it and move on.
- Re-read a file before citing `file:line`; lines drift while the user edits.
- Flag side effects early and once: a script that writes to production, or a
  loop with no bound or sleep that is about to run live.
- Watch for a fix getting lost when a block is rewritten (an assertion, a
  sleep, a flag). That pattern is worth naming in the note.

## 5. The note, when the user says done

Write it from the log, in this order:

1. **Strategy:** the approach in one paragraph and why it suits this task, with
   the ordered steps the user actually took.
2. **Good practices**, at most six, each tied to a snapshot or quote: the ones
   worth keeping, and worth Claude adopting.
3. **To improve**, ranked, at most five. Count what each one cost ("about 15
   saves went to errors one `tsc` run lists together"). Name the root cause,
   which is often tooling rather than habit.
4. **Carry forward:** design points for the next step of the task.
5. **What Claude should do differently:** where your own reading was wrong.

Then make it permanent:

1. Copy the sources to `"/Users/lukas/My Drive/org/roam/sources/<date>-<slug>/"`:
   the log, every snapshot, the baseline diff, and this session's transcript
   (`~/.claude/projects/<project-slug>/<session-id>.jsonl`, the newest file
   there). Copy the transcript again at the very end so it is complete.
2. Add the note with the org-roam skill (`,roam add … - < note.org`), linking
   each source with a `file:` link and the ticket as `--ref`. Don't tag it
   `llm_memory`: it is about one piece of work.
3. Copy any transcripts the user keeps in the repo early. They are untracked
   and can be deleted before the end; in the first session one was lost that
   way.

## Running as the read-only companion

The companion (`claude-companion`, sandboxed by nono) can watch, but cannot
save the result:

- Write and Edit are denied, so write the snapshots, the log and the note
  through Bash, under `/tmp/claude-companion-$UID/`.
- The roam directory is read-only. At the end, print the note in full and
  list the source files, so the user or a main session can save them with the
  steps above.

## Example

The first session (W-3744, 2026-12-18) is roam note
`74e79623-de25-4507-9de7-27b8f49104d6`, with its sources next to it.
