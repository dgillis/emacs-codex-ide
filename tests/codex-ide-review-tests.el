;;; codex-ide-review-tests.el --- Tests for Codex reviews -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the review picker and its transcript behavior.

;;; Code:

(require 'ert)
(require 'codex-ide)
(require 'codex-ide-test-fixtures)

(ert-deftest codex-ide-review-reload-updates-the-existing-instructions-keymap ()
  (let ((codex-ide-review-instructions-mode-map (make-sparse-keymap)))
    (define-key codex-ide-review-instructions-mode-map (kbd "C-c C-c") #'ignore)
    (define-key codex-ide-review-instructions-mode-map (kbd "C-c C-z") #'ignore)
    (load "codex-ide-review.el" nil t)
    (with-temp-buffer
      (codex-ide-review-instructions-mode)
      (should (eq (key-binding (kbd "C-c C-c"))
                  #'codex-ide-review-submit-instructions))
      (should (eq (key-binding (kbd "C-c C-k"))
                  #'codex-ide-review-cancel-instructions))
      (should (eq (key-binding (kbd "C-c C-z")) #'ignore)))))

(ert-deftest codex-ide-review-requires-a-live-session ()
  (codex-ide-test-with-fake-processes
    (let* ((process (make-pipe-process :name "review-test"))
           (session (make-codex-ide-session :process process :thread-id "thread-1")))
      (should-error (codex-ide-review--ensure-session-ready nil) :type 'user-error)
      (should (eq (codex-ide-review--ensure-session-ready session) session))
      (delete-process process)
      (should-error (codex-ide-review--ensure-session-ready session) :type 'user-error))))

(ert-deftest codex-ide-review-sends-the-selected-target ()
  (codex-ide-test-with-fake-processes
    (with-temp-buffer
      (let ((session (make-codex-ide-session
                      :buffer (current-buffer)
                      :process (make-pipe-process :name "review-test")
                      :thread-id "thread-1"))
            request)
        (setq-local codex-ide--session session)
        (pcase-dolist (`(,choice ,input ,target)
                       '(("Uncommitted changes" nil
                          ((type . "uncommittedChanges")))
                         ("Compare with a base branch" " main "
                          ((type . "baseBranch") (branch . "main")))
                         ("Review a commit" " abc123 "
                          ((type . "commit") (sha . "abc123")))))
          (setq request nil)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) choice))
                    ((symbol-function 'read-string)
                     (lambda (&rest _) input))
                    ((symbol-function 'codex-ide--request-sync)
                     (lambda (&rest args) (setq request args))))
            (codex-ide-review))
          (should (equal request
                         (list session "review/start"
                               `((threadId . "thread-1") (target . ,target))))))))))

(ert-deftest codex-ide-review-custom-instructions-remain-editable-after-error ()
  (codex-ide-test-with-fixture temporary-file-directory
    (codex-ide-test-with-fake-processes
      (with-temp-buffer
        (let ((session (make-codex-ide-session
                        :buffer (current-buffer)
                        :process (make-pipe-process :name "review-test")
                        :thread-id "thread-1"))
              (instructions "Check the error handling.\nKeep it concise.")
              (reject-request t)
              buffer)
          (setq-local codex-ide--session session)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "Custom instructions"))
                    ((symbol-function 'codex-ide-display-buffer)
                     (lambda (buffer &rest _) buffer))
                    ((symbol-function 'codex-ide--request-sync)
                     (lambda (request-session method params)
                       (should (eq request-session session))
                       (should (equal method "review/start"))
                       (should (equal params
                                      `((threadId . "thread-1")
                                        (target . ((type . "custom")
                                                   (instructions . ,instructions))))))
                       (when reject-request
                         (user-error "Review request rejected")))))
            (setq buffer (codex-ide-review))
            (with-current-buffer buffer
              (insert instructions)
              (should-error (codex-ide-review-submit-instructions)
                            :type 'user-error)
              (should (buffer-live-p buffer))
              (should (equal (buffer-string) instructions))
              (should-not buffer-read-only)
              (setq reject-request nil)
              (codex-ide-review-submit-instructions))
            (should-not (buffer-live-p buffer))))))))

(ert-deftest codex-ide-review-start-preserves-the-editable-draft ()
  (codex-ide-test-with-fixture temporary-file-directory
    (codex-ide-test-with-fake-processes
      (with-temp-buffer
        (codex-ide-session-mode)
        (let ((session (make-codex-ide-session
                        :buffer (current-buffer)
                        :directory default-directory
                        :process (make-pipe-process :name "review-test")
                        :pending-requests (make-hash-table)
                        :thread-id "thread-1"
                        :status "idle"))
              (draft "Unsent draft"))
          (setq-local codex-ide--session session)
          (codex-ide--insert-input-prompt session draft)
          (let ((prompt (codex-ide-session-input-overlay session)))
            (cl-letf (((symbol-function 'codex-ide-review--read-target)
                       (lambda () '((type . "uncommittedChanges"))))
                      ((symbol-function 'codex-ide--request-sync)
                       (lambda (request-session _method _params)
                         (codex-ide--handle-notification
                          request-session
                          '((method . "turn/started")
                            (params . ((threadId . "thread-1")
                                       (turn . ((id . "review-turn"))))))))))
              (codex-ide-review))
            (should (equal (codex-ide-session-current-turn-id session) "review-turn"))
            (should (eq (codex-ide-session-input-overlay session) prompt))
            (should (equal (codex-ide--current-input session) draft))
            (codex-ide--handle-notification
             session
             '((method . "turn/completed")
               (params . ((threadId . "thread-1")
                          (turn . ((id . "review-turn")
                                   (status . "completed")))))))
            (should (eq (codex-ide-session-input-overlay session) prompt))
            (should (equal (codex-ide--current-input session) draft))))))))

(provide 'codex-ide-review-tests)

;;; codex-ide-review-tests.el ends here
