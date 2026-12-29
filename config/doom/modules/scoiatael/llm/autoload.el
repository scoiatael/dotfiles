;;; scoiatael/llm/autoloads.el -*- lexical-binding: t; -*-

;;; Companion agent (read-only ACP agent)

(defcustom scoiatael/companion-backend 'maki
  "Which ACP agent backs the companion shell.

`maki' runs `maki acp'; `claude' runs claude-agent-acp; `opencode'
runs `opencode2 acp'.  See `modules/aspects/companion.nix'.  Existing
shells keep the backend they started with; `agent-shell-restart' picks
up a change."
  :type '(choice (const maki) (const claude) (const opencode))
  :group 'agent-shell)

(defvar scoiatael/maki-companion-acp-command '("maki-companion" "acp")
  "Command starting the read-only maki ACP server.

Defined in `modules/aspects/companion.nix'.  It resolves the API key
outside the sandbox, points XDG_CONFIG_HOME at the companion's own maki
config \(which is what drops the write tools), points TMPDIR at the one
writable scratch directory, and execs `maki acp' under the
`maki-companion' nono profile.

The `acp' argument is what selects the server; run `maki-companion' with
no arguments in a terminal to get the same agent as a maki TUI session.")

(defvar scoiatael/claude-companion-acp-command '("claude-companion" "acp")
  "Command starting the read-only claude-agent-acp server.

The claude-agent-acp twin of `scoiatael/maki-companion-acp-command',
also from `modules/aspects/companion.nix'.  Points CLAUDE_CONFIG_DIR at
the companion's own config -- settings.json denying the write tools, the
companion prompt as CLAUDE.md -- and runs under the `claude-companion'
nono profile.  Without `acp' it starts the Claude Code TUI on that same
config instead.")

(defvar scoiatael/opencode-companion-acp-command '("opencode-companion" "acp")
  "Command starting the read-only OpenCode ACP server.

Defined in `modules/aspects/companion.nix'.  It passes the shared
companion prompt, isolates OpenCode's writable state, and runs OpenCode
under Fence with project writes disabled.")

(defvar scoiatael/claude-companion-disallowed-tools
  ["Write" "Edit" "NotebookEdit"]
  "Tools claude-agent-acp is started without.

Sent as `_meta.claudeCode.options.disallowedTools', which the adapter
merges into the Claude Agent SDK options, so the model never sees them.
This is the counterpart of disabling maki's write/edit plugins; the
`permissions.deny' list in the companion settings.json is the second
layer, and the nono profile the third.

A vector rather than a list: it has to reach the agent as a JSON array,
and a list of strings would be ambiguous with an alist.")

(defun scoiatael/claude-companion-session-meta ()
  "Return the `_meta' claude-agent-acp gets with session-creating requests."
  `((claudeCode
     . ((options
         . ((disallowedTools . ,scoiatael/claude-companion-disallowed-tools)
            ;; Recent Claude models default `thinking.display' to "omitted",
            ;; which streams signature-only blocks with no visible text.  The
            ;; same request agent-shell's own Claude config makes.
            (thinking . ((type . "adaptive")
                         (display . "summarized")))))))))

(defvar scoiatael/agent-shell-companion-denied-tool-kinds '("edit" "delete" "move")
  "ACP tool-call kinds the companion is never allowed to run.

Everything else is auto-approved, `execute' included. Backend sandbox
policies provide the filesystem boundary for shell commands.")

(defun scoiatael/agent-shell-companion-client-maker (command)
  "Return a client maker running COMMAND, a list of program and arguments."
  (lambda (buffer)
    (agent-shell--make-acp-client
     :command (car command)
     :command-params (cdr command)
     :environment-variables (agent-shell-make-environment-variables
                             :inherit-env t)
     :context-buffer buffer)))

;;;###autoload
(defun scoiatael/agent-shell-maki-companion-config ()
  "Return the agent-shell configuration for the companion agent.

Which backend it runs is `scoiatael/companion-backend'.  The
`:identifier' is the same either way, so the buffer lookup in
`scoiatael/agent-shell-companion-buffer' and the auto-approval in
`scoiatael/agent-shell-companion-permission-responder' need not care."
  (apply
   #'agent-shell-make-agent-config
   :identifier 'maki-companion
   :shell-prompt "Companion> "
   :shell-prompt-regexp "Companion> "
   :install-instructions
   "Provided by the `companion' aspect. Run a home-manager switch to install it."
   (pcase scoiatael/companion-backend
     ('maki
      (list :mode-line-name "Maki companion"
            :buffer-name "Maki companion"
            :client-maker (scoiatael/agent-shell-companion-client-maker
                           scoiatael/maki-companion-acp-command)))
      ('claude
       (list :mode-line-name "Claude companion"
             :buffer-name "Claude companion"
             :client-maker (scoiatael/agent-shell-companion-client-maker
                            scoiatael/claude-companion-acp-command)
             ;; MCP servers deliberately absent: backends get them from
             ;; nix, so `programs.mcp.servers' stays the single registry.
             :session-meta (scoiatael/claude-companion-session-meta)))
      ('opencode
       (list :mode-line-name "OpenCode companion"
             :buffer-name "OpenCode companion"
             :client-maker (scoiatael/agent-shell-companion-client-maker
                            scoiatael/opencode-companion-acp-command)))
      (backend (user-error "Unknown `scoiatael/companion-backend': %s" backend)))))

(defun scoiatael/agent-shell-companion-buffer ()
  "Return this project's companion shell buffer, starting one if needed.

Deliberately not `agent-shell--dwim' or `agent-shell-shell-buffer': both
end up in `agent-shell--shell-buffer', whose last resort is prompting for
an agent, and `--dwim' ignores its :config unless :new-shell is set."
  (or (seq-find (lambda (buffer)
                  (eq 'maki-companion
                      (map-elt (agent-shell-get-config buffer) :identifier)))
                (agent-shell-project-buffers))
      (agent-shell-start :config (scoiatael/agent-shell-maki-companion-config))))

;;;###autoload
(defun scoiatael/agent-shell-maki-companion ()
  "Start, or switch to, the read-only companion shell."
  (interactive)
  (let ((buffer (scoiatael/agent-shell-companion-buffer)))
    (if-let* ((window (get-buffer-window buffer)))
        (select-window window)
      (select-window (display-buffer buffer agent-shell-display-action)))))

;;;###autoload
(defun scoiatael/agent-shell-companion-permission-responder (permission)
  "Answer PERMISSION without prompting, in companion shells only.

Returns nil elsewhere, so other agents keep the interactive dialog."
  (when (eq 'maki-companion
            (map-elt (agent-shell-get-config (current-buffer)) :identifier))
    (let* ((kind (map-elt (map-elt permission :tool-call) :kind))
           (wanted (if (member kind scoiatael/agent-shell-companion-denied-tool-kinds)
                       "reject_once"
                     "allow_once")))
      (when-let* ((choice (seq-find (lambda (option)
                                      (equal (map-elt option :kind) wanted))
                                    (map-elt permission :options))))
        (funcall (map-elt permission :respond) (map-elt choice :option-id))
        t))))

(defvar scoiatael/agent-shell-companion-review-prompt
  "Review this for anything worth changing. Skip praise and summary."
  "Default request sent by `scoiatael/agent-shell-companion-review'.")

;;;###autoload
(defun scoiatael/agent-shell-companion-review (&optional arg)
  "Ask the companion agent about the region, or the whole buffer.

Sends a `file:line-line' reference rather than the text itself: the agent
can read the file, the transcript stays short, and the reference keeps
pointing at the right place as the buffer changes.

With prefix ARG, prompt for the question instead of using
`scoiatael/agent-shell-companion-review-prompt'."
  (interactive "P")
  (unless (buffer-file-name)
    (user-error "Buffer is not visiting a file"))
  (let* ((root (if-let* ((project (project-current)))
                   (project-root project)
                 default-directory))
         (target (if (use-region-p)
                     (format "%s:%d-%d"
                             (file-relative-name (buffer-file-name) root)
                             (line-number-at-pos (region-beginning))
                             (line-number-at-pos (max (region-beginning)
                                                      (1- (region-end)))))
                   (format "%s:%d"
                           (file-relative-name (buffer-file-name) root)
                           (line-number-at-pos (point)))))
         (question (if arg
                       (read-string (format "Ask about %s: " target)
                                    scoiatael/agent-shell-companion-review-prompt)
                     scoiatael/agent-shell-companion-review-prompt)))
    (deactivate-mark)
    (agent-shell-insert :text (format "%s\n\n%s" question target)
                        :submit t
                        :shell-buffer (scoiatael/agent-shell-companion-buffer))))

;;;###autoload
(defun scoiatael/agent-shell-dot-subdir (subdir)
  "Return SUBDIR under XDG state, keyed by the flattened project path.
Keeps transcripts out of the repo, so they outlive worktree cleanup."
  (require 'xdg)
  (let ((project (replace-regexp-in-string
                  "/" "-" (string-trim (agent-shell-cwd) "/" "/"))))
    (file-name-concat (xdg-state-home) "agent-shell" project subdir)))
