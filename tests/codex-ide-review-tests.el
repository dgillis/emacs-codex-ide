;;; codex-ide-review-tests.el --- Tests for Codex reviews -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the review picker and its transcript behavior.

;;; Code:

(require 'ert)
(require 'codex-ide)
(require 'codex-ide-test-fixtures)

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
