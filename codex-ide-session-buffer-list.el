;;; codex-ide-session-buffer-list.el --- List Codex session buffers -*- lexical-binding: t; -*-

;;; Commentary:

;; Tabulated listing of live Codex session buffers across all workspaces.

;;; Code:

(require 'seq)
(require 'codex-ide)
(require 'codex-ide-session-list)

(defvar codex-ide-session-buffer-list-mode-map
  (make-sparse-keymap)
  "Keymap for `codex-ide-session-buffer-list-mode'.")

(set-keymap-parent codex-ide-session-buffer-list-mode-map
                   codex-ide-session-list-mode-map)
(define-key codex-ide-session-buffer-list-mode-map
            (kbd "K")
            #'codex-ide-session-buffer-list-delete-buffer)
(define-key codex-ide-session-buffer-list-mode-map
            (kbd "l")
            #'codex-ide-session-buffer-list-redisplay)

(define-derived-mode codex-ide-session-buffer-list-mode codex-ide-session-list-mode
  "Codex-Buffers"
  "Mode for listing live Codex session buffers.")

(defconst codex-ide-session-buffer-list--metadata-fallback-timeout 1.0
  "Maximum seconds to spend reading missing thread timestamps per refresh.")

(defun codex-ide-session-buffer-list--last-prompt-text (session)
  "Return the last non-empty prompt text from SESSION's live buffer."
  (when-let* ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (let (candidate)
            (goto-char (point-max))
            (while (and (not candidate)
                        (re-search-backward "^> " nil t))
              (when (get-text-property (point) codex-ide-prompt-start-property)
                (let* ((end (next-single-char-property-change
                             (point)
                             'face
                             nil
                             (point-max)))
                       (text (string-trim
                              (string-remove-prefix
                               "> "
                               (buffer-substring-no-properties (point) end)))))
                  (unless (string-empty-p text)
                    (setq candidate text)))))
            candidate))))))

(defun codex-ide-session-buffer-list--preview (session)
  "Return the display preview for SESSION."
  (let ((preview (or (codex-ide-session-buffer-list--last-prompt-text session)
                     "")))
    (setq preview
          (replace-regexp-in-string
           "[\n\r]+"
           "↵"
           (codex-ide--thread-choice-preview preview)))
    (if (string-empty-p preview) "Untitled" preview)))

(defun codex-ide-session-buffer-list--store-thread-metadata (sessions)
  "Return indexed metadata by thread ID for SESSIONS sharing a store."
  (let ((metadata (make-hash-table :test #'equal))
        (thread-ids
         (seq-uniq
          (delq nil (mapcar #'codex-ide-session-thread-id sessions)))))
    (while thread-ids
      (let ((batch (seq-take thread-ids
                             codex-ide-thread-list-max-included-thread-ids)))
        (condition-case err
            (dolist (thread
                     (codex-ide--list-threads
                      (car sessions)
                      :included-thread-ids batch))
              (puthash (alist-get 'id thread) thread metadata))
          (error
           (codex-ide-log-message (car sessions) "Live session metadata lookup failed: %s"
                                  (error-message-string err))))
        (setq thread-ids (nthcdr (length batch) thread-ids))))
    metadata))

(defun codex-ide-session-buffer-list--read-missing-metadata (sessions metadata)
  "Fill in missing entries in METADATA by reading SESSIONS' own threads."
  (let ((deadline (+ (float-time)
                     codex-ide-session-buffer-list--metadata-fallback-timeout)))
    (while (and sessions (< (float-time) deadline))
      (let* ((session (pop sessions))
             (thread-id (codex-ide-session-thread-id session))
             (remaining (- deadline (float-time))))
        (when (and thread-id (> remaining 0)
                   (not (alist-get 'updatedAt (gethash session metadata)))
                   (codex-ide--live-session-p session))
          (let ((codex-ide-request-timeout (min codex-ide-request-timeout remaining)))
            (condition-case err
                (when-let* ((thread (alist-get 'thread
                                              (codex-ide--read-thread session thread-id)))
                            ((equal (alist-get 'id thread) thread-id)))
                  (puthash session thread metadata))
              (error
               (codex-ide-log-message session "Live session thread read failed: %s"
                                      (error-message-string err))))))))))

(defun codex-ide-session-buffer-list--thread-metadata (sessions)
  "Return a hash table of thread metadata keyed by session in SESSIONS."
  (let* ((metadata (make-hash-table :test #'eq))
         (groups
          (seq-group-by
           (lambda (session)
             ;; Give each session without a known Codex home its own lookup.
             (or (codex-ide--session-metadata-get session :codex-home)
                 (make-symbol "unknown-codex-home")))
           (seq-filter #'codex-ide-session-thread-id sessions))))
    (dolist (group groups)
      (let* ((members (cdr group))
             (threads (codex-ide-session-buffer-list--store-thread-metadata
                       members)))
        (dolist (session members)
          (when-let* ((thread (gethash (codex-ide-session-thread-id session)
                                       threads)))
            (puthash session thread metadata)))))
    (codex-ide-session-buffer-list--read-missing-metadata sessions metadata)
    metadata))

(defun codex-ide-session-buffer-list--entries ()
  "Return tabulated entries for live Codex session buffers."
  (let ((sessions
         (sort (copy-sequence (codex-ide--session-buffer-sessions))
               (lambda (left right)
                 (string-lessp (buffer-name (codex-ide-session-buffer left))
                               (buffer-name (codex-ide-session-buffer right)))))))
    (let ((thread-metadata
           (codex-ide-session-buffer-list--thread-metadata
            sessions)))
      (mapcar
       (lambda (session)
         (let* ((buffer (codex-ide-session-buffer session))
                (thread (gethash session thread-metadata))
                (updated (when (and thread
                                    (equal (alist-get 'id thread)
                                           (codex-ide-session-thread-id session)))
                           (codex-ide--format-thread-updated-at
                            (alist-get 'updatedAt thread))))
                (status (codex-ide-renderer-status-label
                         (codex-ide-session-status session))))
           (list session
                 (vector (codex-ide-session-list-cell
                          (buffer-name buffer)
                          'codex-ide-session-list-primary-face)
                         (codex-ide-session-list-cell
                          status
                          'codex-ide-session-list-status-face)
                         (codex-ide-session-list-cell
                          updated
                          'codex-ide-session-list-time-face)
                         (codex-ide-session-list-cell
                          (codex-ide-session-buffer-list--preview session)
                          'codex-ide-session-list-primary-face)))))
       sessions))))

(defun codex-ide-session-buffer-list--visit (session)
  "Visit SESSION's buffer."
  (when (buffer-live-p (codex-ide-session-buffer session))
    (codex-ide--show-session-buffer session)))

(defun codex-ide-session-buffer-list-delete-buffer ()
  "Kill the session buffer for the row at point or every row in the active region."
  (interactive)
  (let* ((sessions (codex-ide-session-list-selected-ids))
         (count (length sessions)))
    (dolist (session sessions)
      (let ((buffer (and (codex-ide-session-p session)
                         (codex-ide-session-buffer session))))
        (unless (buffer-live-p buffer)
          (user-error "Session buffer is no longer live"))))
    (when (y-or-n-p
           (if (= count 1)
               (let* ((session (car sessions))
                      (buffer (codex-ide-session-buffer session)))
                 (format "Kill Codex session buffer %s? " (buffer-name buffer)))
             (format "Kill %d Codex session buffers? " count)))
      (let ((kill-buffer-query-functions nil))
        (dolist (session sessions)
          (kill-buffer (codex-ide-session-buffer session))))
      (tabulated-list-print t))))

(defun codex-ide-session-buffer-list-redisplay ()
  "Regenerate the session buffer list using current session state."
  (interactive)
  (tabulated-list-print t))

;;;###autoload
(defun codex-ide-session-buffer-list ()
  "Show a tabulated list of live Codex session buffers."
  (interactive)
  (let ((buffer
         (codex-ide-session-list--setup
          "*Codex Session Buffers*"
          #'codex-ide-session-buffer-list-mode
          [("Buffer" 28 t)
           ("Status" 14 t)
           ("Updated" 16 t)
           ("Preview" 48 t)]
          #'codex-ide-session-buffer-list--entries
          #'codex-ide-session-buffer-list--visit
          '("Buffer" . nil))))
    (pop-to-buffer buffer)))

(provide 'codex-ide-session-buffer-list)

;;; codex-ide-session-buffer-list.el ends here
