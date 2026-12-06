;;; config/doom/autoload.el -*- lexical-binding: t; -*-

(defvar scoiatael/nix-link-hint-url-regexp "github:[^\"'[:space:]]+" )

;;;###autoload
(defun scoiatael/nix-link-hint--next-text-url (bound)
  "Find the next text url.
Only search the range between just after the point and BOUND."
  (link-hint--next-regexp scoiatael/nix-link-hint-url-regexp bound))

;;;###autoload
(defun scoiatael/nix-link-hint--text-url-at-point-p ()
  "Return the text url at the point or nil."
  (let ((url (thing-at-point-url-at-point t)))
    (and url
         (string-match-p scoiatael/nix-link-hint-url-regexp url)
         url)))

;;;###autoload
(defun scoiatael/nix-link-hint--text-url-open (url)
  ;; Convert "github:owner/repo" to "https://github.com/owner/repo"
  (let ((web-url (replace-regexp-in-string
                  "\\`github:"
                  "https://github.com/"
                  url)))
    (browse-url web-url)))
