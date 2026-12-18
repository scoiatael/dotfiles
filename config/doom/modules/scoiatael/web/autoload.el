;;; scoiatael/web/autoload.el -*- lexical-binding: t; -*-

;;;###autoload
(defun scoiatael/convert-tailwind-theme-def ()
  "Convert Tailwind theme JSON to CSS custom properties."
  (interactive)
  (let ((start (region-beginning))
        (end (region-end)))
    (save-excursion
      (goto-char start)
      (while (re-search-forward "\"\\([-a-z0-9]+\\)\": \"\\(.+\\)\",?" end t)
        (replace-match "--color-\\1: \\2;")))))

;;; `scoiatael/unignore-mode': run chosen project tools on a file the project's
;;; own configs ignore. A file opts in with e.g.
;;;   // -*- unignore-tools: (prettier oxlint tsc) -*-

;;;###autoload
(defvar-local unignore-tools nil
  "Tools `scoiatael/unignore-mode' runs here: symbols from
`scoiatael/unignore-formatters' and `scoiatael/unignore-checkers'.")
;; Symbols only name tools; unknown ones are skipped, so any list is safe.
;;;###autoload
(put 'unignore-tools 'safe-local-variable
     (lambda (value) (and (proper-list-p value) (seq-every-p #'symbolp value))))

(defvar-local scoiatael/unignore--procs nil)
(defvar-local scoiatael/unignore--run 0
  "Counts backend calls; flymake rejects reports from any run but the latest.")
(defvar-local scoiatael/unignore--last nil
  "Diagnostics from the last run, re-reported while the buffer is unsaved.")

(defun scoiatael/unignore--find (name)
  "Absolute path of the nearest NAME above the current file, or nil."
  (when-let* ((dir (locate-dominating-file (buffer-file-name) name)))
    (expand-file-name name dir)))

(defun scoiatael/unignore--bin (name config)
  "NAME from node_modules/.bin next to CONFIG, else from PATH."
  (let ((local (expand-file-name (concat "node_modules/.bin/" name)
                                 (file-name-directory config))))
    (if (file-executable-p local) local (executable-find name))))

(defun scoiatael/unignore--write-json (file data)
  "Write DATA as JSON to FILE, unless FILE already holds exactly that."
  (let ((json (json-encode data)))
    (unless (and (file-exists-p file)
                 (string= json (with-temp-buffer
                                 (insert-file-contents file)
                                 (buffer-string))))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert json)))
    file))

(defun scoiatael/unignore--config (file name data)
  "Write DATA as config NAME for FILE under XDG cache; return its path."
  (require 'xdg)
  (scoiatael/unignore--write-json
   (file-name-concat (xdg-cache-home) "unignore"
                     (replace-regexp-in-string "/" "-" (string-trim file "/" "/"))
                     name)
   data))

(defun scoiatael/unignore--oxlint (file)
  "oxlint on FILE with the nearest .oxlintrc.json, minus its ignorePatterns."
  (when-let* ((config (scoiatael/unignore--find ".oxlintrc.json"))
              (bin (scoiatael/unignore--bin "oxlint" config)))
    (list (file-name-directory config)
          (list bin "--format" "unix" "-c"
                (scoiatael/unignore--config
                 file "oxlintrc.json"
                 `((extends . [,config]) (ignorePatterns . [])))
                file)
          "^\\(.+\\):\\([0-9]+\\):\\([0-9]+\\): \\(.*\\) \\[\\(Error\\|Warning\\)/.*\\]$")))

(defun scoiatael/unignore--tsc (file)
  "tsc on FILE alone, with the nearest tsconfig.json's compiler options."
  (when-let* ((config (scoiatael/unignore--find "tsconfig.json"))
              (bin (scoiatael/unignore--bin "tsc" config)))
    (list (file-name-directory config)
          (list bin "--pretty" "false" "-p"
                (scoiatael/unignore--config
                 file "tsconfig.json"
                 ;; typeRoots resolve against the generated file's directory.
                 `((extends . ,config)
                   (compilerOptions
                    . ((noEmit . t)
                       (typeRoots . [,(expand-file-name
                                       "node_modules/@types"
                                       (file-name-directory config))])))
                   (include . [])
                   (files . [,file]))))
          "^\\(.+\\)(\\([0-9]+\\),\\([0-9]+\\)): \\(?5:error\\|warning\\) TS[0-9]+: \\(?4:.*\\)$")))

(defvar scoiatael/unignore-checkers
  '((oxlint . scoiatael/unignore--oxlint)
    (tsc . scoiatael/unignore--tsc))
  "Checkers `unignore-tools' can name. Each function takes FILE and returns
\(DIR COMMAND REGEXP), or nil when the tool or its config is missing.
REGEXP groups: 1 path relative to DIR, 2 line, 3 column, 4 message, 5 severity.")

(defvar scoiatael/unignore-formatters
  '((prettier . prettier-no-ignore))
  "Formatters `unignore-tools' can name, mapped to `apheleia-formatters' entries.")

(defun scoiatael/unignore--commands (file)
  "Checks named in `unignore-tools' for FILE, each as (NAME DIR COMMAND REGEXP)."
  (delq nil
        (mapcar (lambda (tool)
                  (when-let* ((fn (alist-get tool scoiatael/unignore-checkers))
                              (spec (funcall fn file)))
                    (cons (symbol-name tool) spec)))
                unignore-tools)))

(defun scoiatael/unignore--parse (name output regexp file dir)
  "Turn OUTPUT lines matching REGEXP into (LINE COL TYPE MSG) for FILE.
Paths in OUTPUT are relative to DIR."
  (let (diags)
    (dolist (line (split-string output "\n" t))
      (when (and (string-match regexp line)
                 (file-equal-p (expand-file-name (match-string 1 line) dir) file))
        (push (list (string-to-number (match-string 2 line))
                    (string-to-number (match-string 3 line))
                    (if (string-equal-ignore-case (match-string 5 line) "error")
                        :error :warning)
                    (format "%s [%s]" (match-string 4 line) name))
              diags)))
    diags))

(defun scoiatael/unignore--to-flymake (buffer diags)
  "Convert (LINE COL TYPE MSG) entries into flymake diagnostics in BUFFER."
  (with-current-buffer buffer
    (mapcar (pcase-lambda (`(,line ,col ,type ,msg))
              (let ((region (flymake-diag-region buffer line col)))
                (flymake-make-diagnostic buffer (car region) (cdr region) type msg)))
            diags)))

(defun scoiatael/unignore-flymake (report-fn &rest _)
  "Flymake backend running oxlint and tsc on the saved file.
The tools read the file from disk, so an unsaved buffer gets the last results."
  ;; Bump the run first: deleting a process runs its sentinel synchronously.
  (let* ((run (cl-incf scoiatael/unignore--run))
         (_ (mapc #'delete-process (seq-filter #'process-live-p scoiatael/unignore--procs)))
         (file (buffer-file-name))
         (buffer (current-buffer))
         (commands (and file (not (buffer-modified-p))
                        (scoiatael/unignore--commands file))))
    (cond
     ((buffer-modified-p)
      (funcall report-fn (scoiatael/unignore--to-flymake buffer scoiatael/unignore--last)))
     ((null commands) (funcall report-fn nil))
     (t
      (let ((pending (length commands))
            (collected nil))
        (setq scoiatael/unignore--procs
              (mapcar
               (pcase-lambda (`(,name ,dir ,command ,regexp))
                 (let ((out (generate-new-buffer (format " *unignore %s*" name)))
                       (default-directory dir))
                   (make-process
                    :name (concat "unignore-" name)
                    :buffer out
                    :command command
                    :connection-type 'pipe
                    :noquery t
                    :sentinel
                    (lambda (proc _event)
                      (unless (process-live-p proc)
                        (unwind-protect
                            (when (and (buffer-live-p buffer)
                                       (eql run (buffer-local-value
                                                 'scoiatael/unignore--run buffer)))
                              (setq collected
                                    (nconc collected
                                           (scoiatael/unignore--parse
                                            name (with-current-buffer out (buffer-string))
                                            regexp file dir)))
                              (when (zerop (cl-decf pending))
                                (with-current-buffer buffer
                                  (setq scoiatael/unignore--last collected))
                                (funcall report-fn
                                         (scoiatael/unignore--to-flymake buffer collected))))
                          (kill-buffer out)))))))
               commands)))))))

;;;###autoload
(define-minor-mode scoiatael/unignore-mode
  "Run the tools in `unignore-tools' even where the project ignores this file.
Formatters run on save; checkers report through flymake after each save."
  :lighter " Unign"
  (if scoiatael/unignore-mode
      (let ((formatters (delq nil (mapcar (lambda (tool)
                                            (alist-get tool scoiatael/unignore-formatters))
                                          unignore-tools))))
        (when formatters
          (setq-local apheleia-formatter formatters))
        (when (seq-some (lambda (tool) (assq tool scoiatael/unignore-checkers)) unignore-tools)
          (add-hook 'flymake-diagnostic-functions #'scoiatael/unignore-flymake nil t)
          (flymake-mode 1)
          (flymake-start)))
    (kill-local-variable 'apheleia-formatter)
    (remove-hook 'flymake-diagnostic-functions #'scoiatael/unignore-flymake t)))

;;;###autoload
(defun scoiatael/unignore-choose-tools (tools)
  "Set this buffer's `unignore-tools' to TOOLS and turn on the mode."
  (interactive
   (list (mapcar #'intern
                 (completing-read-multiple
                  "Tools: " (mapcar (lambda (entry) (symbol-name (car entry)))
                                    (append scoiatael/unignore-formatters
                                            scoiatael/unignore-checkers))))))
  (scoiatael/unignore-mode -1)
  (setq unignore-tools tools)
  (scoiatael/unignore-mode 1))

;;;###autoload
(defun scoiatael/unignore-from-local-variable ()
  "Turn on `scoiatael/unignore-mode' when the file sets `unignore-tools'."
  (when unignore-tools
    (scoiatael/unignore-mode 1)))

;;;###autoload
(defun scoiatael/unignore-reattach ()
  "Re-add the flymake backend after eglot replaces the buffer's backends."
  (when scoiatael/unignore-mode
    (add-hook 'flymake-diagnostic-functions #'scoiatael/unignore-flymake nil t)))
