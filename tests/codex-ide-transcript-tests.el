;;; codex-ide-transcript-tests.el --- Tests for transcript handling -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for shell argument parsing in the transcript.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'codex-ide)

(ert-deftest codex-ide-transcript-parses-long-shell-argument-with-linear-allocation ()
  (cl-flet ((allocated-string-chars (size)
              (let* ((argument (make-string size ?x))
                     (command (concat "echo '" argument "'"))
                     ;; The fifth counter tracks characters in allocated strings.
                     (before (nth 4 (memory-use-counts)))
                     (words (codex-ide--split-shell-words command))
                     (allocated (- (nth 4 (memory-use-counts)) before)))
                (should (equal words (list "echo" argument)))
                allocated)))
    (let ((small (allocated-string-chars 2048))
          (large (allocated-string-chars 4096)))
      (should (<= large (* 3 small))))))

(ert-deftest codex-ide-transcript-shell-arguments-preserve-raw-byte-characters ()
  (let* ((raw-byte (unibyte-char-to-multibyte 255))
         (script (concat "echo a" (char-to-string raw-byte)))
         (word (cadr (codex-ide--split-shell-words script))))
    (should (multibyte-string-p word))
    (should (= (aref word 1) raw-byte))))

(provide 'codex-ide-transcript-tests)
;;; codex-ide-transcript-tests.el ends here
