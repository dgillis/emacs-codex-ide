;;; codex-ide-review.el --- Start app-server code reviews -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Luca Cartasegna

;;; Commentary:

;; This module provides a native Emacs target picker for Codex app-server
;; reviews.  Git and revision discovery stay on the app-server side; branch
;; names and commit SHAs are passed through as user-entered target values.

;;; Code:

(require 'subr-x)
(require 'text-mode)
(require 'codex-ide-core)
(require 'codex-ide-protocol)
(require 'codex-ide-window)

(defvar-local codex-ide-review--instructions-session nil
  "Codex session associated with the current review instructions buffer.")

(defconst codex-ide-review--target-choices
  '("Uncommitted changes"
    "Compare with a base branch"
    "Review a commit"
    "Custom instructions")
  "Choices shown by the `/review' target picker.")

(defvar codex-ide-review-instructions-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c")
                #'codex-ide-review-submit-instructions)
    (define-key map (kbd "C-c C-k")
                #'codex-ide-review-cancel-instructions)
    map)
  "Keymap for `codex-ide-review-instructions-mode'.")

(define-derived-mode codex-ide-review-instructions-mode text-mode
  "Codex Review"
  "Major mode for entering custom Codex review instructions.

Use `C-c C-c' to start the review and `C-c C-k' to cancel it."
  (setq-local header-line-format
              "Enter review instructions; C-c C-c starts, C-c C-k cancels."))

(defun codex-ide-review--ensure-session-ready (session)
  "Signal a user error unless SESSION is live, threaded, and idle."
  (unless (and session (codex-ide-session-p session))
    (user-error "No Codex session available for review"))
  (let ((process (codex-ide-session-process session)))
    (unless (and process (process-live-p process))
      (user-error "Codex app-server process is not running")))
  (unless (and (stringp (codex-ide-session-thread-id session))
               (not (string-empty-p
                     (codex-ide-session-thread-id session))))
    (user-error "The current session has no active Codex thread"))
  (when (codex-ide-session-current-turn-id session)
    (user-error "Cannot start a review while a turn is running"))
  session)

(defun codex-ide-review--current-session ()
  "Return the current live, idle Codex session ready for review."
  (codex-ide-review--ensure-session-ready
   (codex-ide--get-default-session-for-current-buffer)))

(defun codex-ide-review--start (session target)
  "Start a review in SESSION for typed app-server TARGET data."
  (codex-ide-review--ensure-session-ready session)
  (codex-ide--review-start session target)
  (message "Started Codex review"))

(defun codex-ide-review--read-target ()
  "Read a review target and return its app-server target object."
  (pcase (completing-read "Review target: "
                          codex-ide-review--target-choices
                          nil t nil nil
                          (car codex-ide-review--target-choices))
    ("Uncommitted changes"
     '((type . "uncommittedChanges")))
    ("Compare with a base branch"
     (let ((branch (string-trim (read-string "Base branch: "))))
       (when (string-empty-p branch)
         (user-error "A base branch is required"))
       `((type . "baseBranch")
         (branch . ,branch))))
    ("Review a commit"
     (let ((sha (string-trim (read-string "Commit SHA: "))))
       (when (string-empty-p sha)
         (user-error "A commit SHA is required"))
       `((type . "commit")
         (sha . ,sha))))
    ("Custom instructions"
     'custom)
    (_
     (user-error "Unknown Codex review target"))))

(defun codex-ide-review--show-session (session)
  "Show SESSION's transcript when its buffer is still available."
  (when-let* ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (codex-ide-display-buffer
       buffer codex-ide--display-buffer-other-window-pop-up-action))))

(defun codex-ide-review--open-instructions-buffer (session)
  "Open a custom review instructions buffer associated with SESSION."
  (let ((buffer (generate-new-buffer "*Codex Review Instructions*")))
    (with-current-buffer buffer
      (codex-ide-review-instructions-mode)
      (setq-local codex-ide-review--instructions-session session))
    (codex-ide-display-buffer
     buffer codex-ide--display-buffer-other-window-pop-up-action)))

;;;###autoload
(defun codex-ide-review ()
  "Choose a target and start a Codex app-server review."
  (interactive)
  (let* ((session (codex-ide-review--current-session))
         (target (codex-ide-review--read-target)))
    (if (eq target 'custom)
        (codex-ide-review--open-instructions-buffer session)
      (codex-ide-review--start session target))))

;;;###autoload
(defun codex-ide-review-submit-instructions ()
  "Start the custom review described in the current instructions buffer."
  (interactive)
  (unless (derived-mode-p 'codex-ide-review-instructions-mode)
    (user-error "This command is only available in a review instructions buffer"))
  (let ((session codex-ide-review--instructions-session)
        (instructions
         (string-trim
          (buffer-substring-no-properties (point-min) (point-max)))))
    (codex-ide-review--ensure-session-ready session)
    (when (string-empty-p instructions)
      (user-error "Enter custom review instructions first"))
    (codex-ide--review-start
     session
     `((type . "custom")
       (instructions . ,instructions)))
    (kill-buffer (current-buffer))
    (codex-ide-review--show-session session)
    (message "Started Codex review")))

;;;###autoload
(defun codex-ide-review-cancel-instructions ()
  "Cancel the custom review and close the current instructions buffer."
  (interactive)
  (unless (derived-mode-p 'codex-ide-review-instructions-mode)
    (user-error "This command is only available in a review instructions buffer"))
  (let ((session codex-ide-review--instructions-session))
    (kill-buffer (current-buffer))
    (when (and session (codex-ide-session-p session))
      (codex-ide-review--show-session session))))

(provide 'codex-ide-review)

;;; codex-ide-review.el ends here
