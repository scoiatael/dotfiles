;;; modules/scoiatael/llm/config.el -*- lexical-binding: t; -*-

(after! gptel
  (gptel-make-kagi "Kagi"
    :key (lambda () (password-store-get "kagi-api-token")))

  (setq
   gptel-model 'claude-sonnet-5
   gptel-backend (gptel-make-anthropic "Claude"
                   :stream t
                   :key (lambda () (password-store-get "anthropic-com-api-token"))))

  ;; https://github.com/emacs-evil/evil-collection/issues/642
  (map! :map gptel-context-buffer-mode-map
        :n "q" #'gptel-context-quit
        :n "n" #'gptel-context-next
        :n "p" #'gptel-context-previous
        :n "d" #'gptel-context-flag-deletion
        :n "RET" #'gptel-context-visit) )

;; Read-only companion agent over ACP, sandboxed by nono. Backed by either
;; maki or claude-agent-acp -- see `scoiatael/companion-backend'. The launchers
;; live in modules/aspects/companion.nix, and config/nono/{maki,claude}-companion.json
;; is what actually decides what either of them is allowed to touch.
(use-package! agent-shell
  :when (modulep! +companion)
  :init
  (setq agent-shell-permission-responder-function
        #'scoiatael/agent-shell-companion-permission-responder
        agent-shell-dot-subdir-function #'scoiatael/agent-shell-dot-subdir)
  :config
  (add-to-list 'agent-shell-agent-configs
               #'scoiatael/agent-shell-maki-companion-config)
  ;; A dedicated side window, treemacs style: it survives `delete-other-windows'
  ;; and keeps its width, so the companion stays visible next to the code.
  (setq agent-shell-display-action
        '((display-buffer-in-side-window)
          (side . left)
          (slot . 0)
          (window-width . 0.4)
          (window-parameters . ((no-delete-other-windows . t)))))
  (map! :localleader
        "g g" #'scoiatael/agent-shell-maki-companion
        "g n" #'scoiatael/agent-shell-companion-review))

(use-package! hutch
  :when (modulep! +hutch)
  :config
  (setq hutch-backend
        (gptel-make-anthropic "Claude"
          :key (lambda () (password-store-get "anthropic-com-api-token"))
          :models '(claude-sonnet-5))) )
