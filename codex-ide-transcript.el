;;; codex-ide-transcript.el --- Transcript controller for codex-ide -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Duncan Gillis

;;; Commentary:

;; `codex-ide-transcript' is the controller layer that turns session state and
;; Codex protocol events into transcript updates.
;;
;; This file owns transcript-oriented coordination: deciding when to start or
;; finish visible turns, managing prompt/input lifecycle, tracking item-local
;; render state, formatting session-aware summaries, handling approvals and
;; command-output widgets, rendering session errors, and replaying stored thread
;; data back into a live transcript buffer.
;;
;; Unlike `codex-ide-renderer.el', this module is allowed to depend on
;; codex-ide session structures and controller helpers.  It should depend on
;; `codex-ide-renderer.el' for low-level view behavior instead of reintroducing
;; a second rendering subsystem.  New code here should answer "what transcript
;; change should happen now?" while the renderer answers "how is that change
;; drawn in the buffer?".  Transcript-scoped helpers that remain here should
;; encode transcript semantics such as insertion policy, active-boundary
;; handling, or agent-text property defaults; helpers that only forward to a
;; renderer primitive without adding transcript-specific meaning should live in
;; the renderer or be inlined at the callsite.
;;
;; This file should not become a dumping ground for unrelated application
;; logic.  Generic session primitives belong in `codex-ide-core.el`, command
;; surfaces belong in `codex-ide-transient.el`, and bridge-specific behavior
;; belongs in `codex-ide-mcp-bridge.el`.  When extracting from `codex-ide.el`,
;; prefer moving transcript/session orchestration here and pushing pure view code
;; down into the renderer.

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'codex-ide-approvals-data)
(require 'codex-ide-context)
(require 'codex-ide-core)
(require 'codex-ide-mention)
(require 'codex-ide-header)
(require 'codex-ide-protocol)
(require 'codex-ide-diff-data)
(require 'codex-ide-diff-view)
(require 'codex-ide-errors)
(require 'codex-ide-mcp-elicitation)
(require 'codex-ide-nav)
(require 'codex-ide-renderer)
(require 'codex-ide-slash-command)
(require 'codex-ide-thread-history)
(require 'codex-ide-usage)
(require 'codex-ide-window)

(declare-function codex-ide--ensure-session-for-current-project "codex-ide-session" ())
(declare-function codex-ide--session-for-current-project "codex-ide-session" ())
(declare-function codex-ide--show-session-buffer "codex-ide-session"
                  (session &key newly-created select))
(declare-function codex-ide--sync-prompt-minor-mode "codex-ide-session-mode" (&optional session))
(declare-function codex-ide-session-mode-sync-slash-command-minor-mode
                  "codex-ide-session-mode" (&optional session))
(declare-function codex-ide-session-mode-sync-approval-minor-mode
                  "codex-ide-session-mode" (&optional session))
(declare-function codex-ide-config-effective-value "codex-ide-config" (key &optional session))
(declare-function codex-ide-config-effective-reasoning-effort "codex-ide-config" (&optional session))
(declare-function codex-ide-log-message "codex-ide-log" (session format-string &rest args))

(defvar codex-ide-log-max-lines)
(defvar codex-ide-renderer-render-markdown-during-streaming)
(defvar codex-ide-renderer-markdown-render-max-chars)
(defvar codex-ide-renderer--markdown-table-max-width-override)
(defvar codex-ide-renderer-command-output-fold-on-start)
(defvar codex-ide-renderer-command-output-max-rendered-lines)
(defvar codex-ide-renderer-command-output-max-rendered-chars)
(defvar codex-ide-renderer-streaming-deferred-reveal-function)
(defvar codex-ide-diff-inline-fold-threshold)
(defvar codex-ide-diff-auto-display-policy)
(defvar codex-ide-diff-inline-body-map)
(defvar codex-ide-reasoning-effort)
(defvar codex-ide-resume-summary-turn-limit)
(defvar codex-ide-running-submit-action)
(defvar codex-ide-prompt-placeholder-text)
(defvar codex-ide-placeholder-ellipsis-animation-interval)
(defvar codex-ide-status-placeholder-text-alist)
(defvar codex-ide-steering-placeholder-text)
(defvar codex-ide-loop-session-placeholder-function nil)
(defvar codex-ide-model)
(defvar codex-ide-image-detail)
(defvar codex-ide-image-thumbnail-max-height)
(defvar codex-ide-buffer-display-when-approval-required)
(defvar codex-ide-display-buffer-pop-up-action)
(defvar codex-ide--display-buffer-other-window-pop-up-action)
(defvar codex-ide-log-stream-deltas)
(defvar codex-ide--sessions)
(defvar codex-ide-item-result-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'codex-ide-toggle-item-result-at-point)
    (define-key map (kbd "<return>") #'codex-ide-toggle-item-result-at-point)
    map)
  "Keymap used on expandable item-result transcript text.")

(defvar codex-ide--current-transcript-log-marker nil
  "Marker for the log line associated with the transcript text being inserted.")

(defvar codex-ide--current-agent-item-type nil
  "Item type associated with the agent transcript text being inserted.")

(defvar codex-ide--current-item-detail-marker nil
  "Marker before the current item section's compact-hideable footer.")

(defconst codex-ide-transcript-detail-kind-property
  'codex-ide-transcript-detail-kind
  "Text property identifying semantic transcript detail regions.")

(defconst codex-ide-transcript-item-detail-kind
  'item-detail
  "Detail kind used for collapsible item detail rows.")

(defconst codex-ide-transcript-compact-hidden
  'codex-ide-transcript-compact-hidden
  "Invisible property value used for compact transcript detail rows.")

(defvar codex-ide--preserve-transcript-window-follow-anchor t
  "When non-nil, transcript window restoration may keep following the anchor.

Streaming transcript appends should leave this enabled so windows already
tracking the live tail keep doing so.  Interactive in-place rewrites, such as
expanding or folding a command output block, should bind this to nil so the
clicked window stays where it was.")

(cl-defstruct (codex-ide-transcript-render-context
               (:constructor codex-ide--make-transcript-render-context))
  "Explicit ownership record for one transcript render operation."
  session
  buffer
  start-marker
  end-marker
  local-p)

(defvar codex-ide--transcript-render-context nil
  "Current transcript render ownership context, if any.")

(defvar codex-ide--transcript-render-transaction-depth 0
  "Dynamic depth of nested transcript render transactions.")

(defvar codex-ide--transcript-render-transaction-stack nil
  "Dynamic stack of active transcript render transaction contexts.")

(defmacro codex-ide--with-transcript-render-context (context &rest body)
  "Run BODY while CONTEXT owns transcript rendering."
  (declare (indent 1) (debug (form body)))
  `(let ((codex-ide--transcript-render-context ,context))
     ,@body))

(defun codex-ide--make-transcript-render-context-at
    (session buffer position &optional local)
  "Return a render context for SESSION in BUFFER starting at POSITION.
When LOCAL is non-nil, mark the context as parent-owned local insertion."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (codex-ide--make-transcript-render-context
       :session session
       :buffer buffer
       :start-marker (copy-marker position)
       :end-marker (copy-marker position t)
       :local-p local))))

(defun codex-ide--local-transcript-render-context ()
  "Return the current local transcript render context, if any."
  (when (and (codex-ide-transcript-render-context-p
              codex-ide--transcript-render-context)
             (codex-ide-transcript-render-context-local-p
              codex-ide--transcript-render-context))
    codex-ide--transcript-render-context))

(defun codex-ide--make-local-transcript-render-context ()
  "Return a local render context rooted at current point."
  (codex-ide--make-transcript-render-context-at
   (codex-ide--session-for-buffer (current-buffer))
   (current-buffer)
   (point)
   t))

(defun codex-ide--transcript-render-context-note-position
    (position &optional context)
  "Advance CONTEXT's end marker to POSITION in its buffer."
  (setq context (or context codex-ide--transcript-render-context))
  (when (codex-ide-transcript-render-context-p context)
    (let ((buffer (codex-ide-transcript-render-context-buffer context)))
      (when (buffer-live-p buffer)
        (set-marker
         (codex-ide-transcript-render-context-end-marker context)
         position
         buffer)))))

(defun codex-ide--transcript-render-context-note-point (&optional context)
  "Advance CONTEXT's end marker to current point when it owns this buffer."
  (setq context (or context (codex-ide--local-transcript-render-context)))
  (when (and (codex-ide-transcript-render-context-p context)
             (eq (codex-ide-transcript-render-context-buffer context)
                 (current-buffer)))
    (codex-ide--transcript-render-context-note-position (point) context)))

(defun codex-ide--transcript-render-context-same-target-p (left right)
  "Return non-nil when LEFT and RIGHT render the same transcript target."
  (and (codex-ide-transcript-render-context-p left)
       (codex-ide-transcript-render-context-p right)
       (eq (codex-ide-transcript-render-context-buffer left)
           (codex-ide-transcript-render-context-buffer right))))

(defun codex-ide--transcript-render-context-has-outer-target-p (context stack)
  "Return non-nil when STACK has an outer transaction for CONTEXT's target."
  (and (codex-ide-transcript-render-context-p context)
       (cl-some
        (lambda (outer)
          (codex-ide--transcript-render-context-same-target-p context outer))
        stack)))

(defun codex-ide--finish-transcript-render-transaction (context stack)
  "Finalize CONTEXT unless STACK still contains its transcript target."
  (unless (codex-ide--transcript-render-context-has-outer-target-p context stack)
    (codex-ide--finalize-transcript-render-transaction context)))

(cl-defmacro codex-ide--with-transcript-render-transaction
    ((session buffer &key local) &body body)
  "Run BODY as one transcript render transaction for SESSION in BUFFER.

The transaction starts at current point in BUFFER and records where BODY leaves
point in that buffer."
  (declare (indent 1) (debug ((form form &rest sexp) body)))
  (let ((session-var (make-symbol "session"))
        (buffer-var (make-symbol "buffer"))
        (context-var (make-symbol "context")))
    `(let* ((,session-var ,session)
            (,buffer-var ,buffer)
            (,context-var
             (with-current-buffer ,buffer-var
               (codex-ide--make-transcript-render-context
                :session ,session-var
                :buffer ,buffer-var
                :start-marker (copy-marker (point))
                :end-marker (copy-marker (point) t)
                :local-p ,local))))
       (let ((codex-ide--transcript-render-transaction-depth
              (1+ codex-ide--transcript-render-transaction-depth))
             (codex-ide--transcript-render-transaction-stack
              (cons ,context-var
                    codex-ide--transcript-render-transaction-stack)))
         (codex-ide--with-transcript-render-context ,context-var
						    (unwind-protect
							(progn ,@body)
						      (when (buffer-live-p ,buffer-var)
							(with-current-buffer ,buffer-var
							  (codex-ide--transcript-render-context-note-point
							   ,context-var)))
						      (codex-ide--finish-transcript-render-transaction
						       ,context-var
						       (cdr codex-ide--transcript-render-transaction-stack))))))))

(cl-defmacro codex-ide--with-transcript-render-transaction-at
    ((session buffer position &key local) &body body)
  "Run BODY as a render transaction rooted at POSITION in BUFFER.

This form is for renderer calls that preserve or restore point; BODY should
record the resulting end position with
`codex-ide--transcript-render-context-note-position'."
  (declare (indent 1) (debug ((form form form &rest sexp) body)))
  (let ((session-var (make-symbol "session"))
        (buffer-var (make-symbol "buffer"))
        (position-var (make-symbol "position"))
        (context-var (make-symbol "context")))
    `(let* ((,session-var ,session)
            (,buffer-var ,buffer)
            (,position-var ,position)
            (,context-var
             (codex-ide--make-transcript-render-context-at
              ,session-var
              ,buffer-var
              ,position-var
              ,local)))
       (let ((codex-ide--transcript-render-transaction-depth
              (1+ codex-ide--transcript-render-transaction-depth))
             (codex-ide--transcript-render-transaction-stack
              (cons ,context-var
                    codex-ide--transcript-render-transaction-stack)))
         (codex-ide--with-transcript-render-context ,context-var
						    (unwind-protect
							(progn ,@body)
						      (codex-ide--finish-transcript-render-transaction
						       ,context-var
						       (cdr codex-ide--transcript-render-transaction-stack))))))))

(defmacro codex-ide--with-local-transcript-insertion (&rest body)
  "Run BODY while nested transcript renderers honor current point."
  (declare (indent 0) (debug t))
  (let ((context-var (make-symbol "context")))
    `(let ((,context-var
            (or (codex-ide--local-transcript-render-context)
                (codex-ide--make-local-transcript-render-context))))
       (let ((codex-ide--transcript-render-transaction-depth
              (1+ codex-ide--transcript-render-transaction-depth))
             (codex-ide--transcript-render-transaction-stack
              (cons ,context-var
                    codex-ide--transcript-render-transaction-stack)))
         (codex-ide--with-transcript-render-context ,context-var
						    (unwind-protect
							(progn ,@body)
						      (codex-ide--transcript-render-context-note-point
						       ,context-var)
						      (codex-ide--finish-transcript-render-transaction
						       ,context-var
						       (cdr codex-ide--transcript-render-transaction-stack))))))))

(defun codex-ide--local-transcript-insertion-p ()
  "Return non-nil when a parent renderer owns transcript insertion."
  (codex-ide--local-transcript-render-context))

(defun codex-ide--make-region-writable (start end)
  "Make the region from START to END writable."
  (codex-ide-renderer-make-region-writable start end))

(defun codex-ide--current-agent-text-properties ()
  "Return text properties for agent-originated transcript text."
  (append
   (when (markerp codex-ide--current-transcript-log-marker)
     (list codex-ide-log-marker-property codex-ide--current-transcript-log-marker))
   (when (stringp codex-ide--current-agent-item-type)
     (list codex-ide-agent-item-type-property codex-ide--current-agent-item-type))))

(defun codex-ide--item-detail-text-properties (&optional properties)
  "Return text PROPERTIES with semantic item-detail metadata appended."
  (append properties
          (list codex-ide-transcript-detail-kind-property
                codex-ide-transcript-item-detail-kind)
          (when (and (boundp 'codex-ide-session-transcript-detail-level)
                     (eq codex-ide-session-transcript-detail-level 'compact))
            (list 'invisible codex-ide-transcript-compact-hidden))))

(defun codex-ide--freeze-region (start end)
  "Make the region from START to END read-only."
  (codex-ide-renderer-freeze-region start end))

(defun codex-ide--session-for-buffer (buffer)
  "Return the live Codex session associated with BUFFER."
  (or (and (buffer-live-p buffer)
           (with-current-buffer buffer
             (and (boundp 'codex-ide--session)
                  (codex-ide-session-p codex-ide--session)
                  codex-ide--session)))
      (let (found)
        (dolist (session codex-ide--sessions found)
          (when (and (codex-ide-session-p session)
                     (eq (codex-ide-session-buffer session) buffer))
            (setq found session))))))

(defun codex-ide--append-boundary-position (buffer)
  "Return where transcript text should be inserted in BUFFER.
When a running-input summary is displayed above the active prompt, new
transcript text is inserted before that summary so the summary and prompt remain
at the bottom of the live session."
  (when-let* ((marker (codex-ide--append-boundary-marker buffer)))
    (marker-position marker)))

(defun codex-ide--append-boundary-marker (buffer)
  "Return BUFFER's running-input summary insertion marker."
  (when-let* ((session (codex-ide--session-for-buffer buffer))
              (list-marker (codex-ide--session-metadata-get
                            session
                            :running-input-list-boundary-marker)))
    (when (and (markerp list-marker)
               (eq (marker-buffer list-marker) buffer))
      list-marker)))

(defun codex-ide--active-input-boundary-position (buffer)
  "Return BUFFER's active prompt boundary."
  (when-let* ((marker (codex-ide--active-input-boundary-marker buffer)))
    (marker-position marker)))

(defun codex-ide--active-input-boundary-marker (buffer)
  "Return BUFFER's active prompt insertion boundary marker."
  (when-let* ((session (codex-ide--session-for-buffer buffer)))
    (when (codex-ide--input-prompt-active-p session)
      (let ((marker (or (codex-ide--session-metadata-get
                         session
                         :active-input-boundary-marker)
                        (codex-ide--session-metadata-get
                         session
                         :input-display-start-marker))))
        (when (and (markerp marker)
                   (eq (marker-buffer marker) buffer))
          marker)))))

(defun codex-ide--input-end-marker (&optional session)
  "Return SESSION's active editable input end marker, if live."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (when-let* ((marker (and session
                           (codex-ide--session-metadata-get
                            session
                            :input-end-marker))))
    (let ((buffer (codex-ide-session-buffer session)))
      (when (and (buffer-live-p buffer)
                 (markerp marker)
                 (eq (marker-buffer marker) buffer))
        marker))))

(defun codex-ide--input-end-position (&optional session)
  "Return SESSION's active editable input end position."
  (or (and (codex-ide--input-end-marker session)
           (marker-position (codex-ide--input-end-marker session)))
      (point-max)))

(defun codex-ide--marker-position-in-buffer (marker buffer)
  "Return MARKER's position when MARKER belongs to BUFFER."
  (when (and (markerp marker)
             (eq (marker-buffer marker) buffer))
    (marker-position marker)))

(defun codex-ide--marker-live-in-buffer-p (marker buffer)
  "Return non-nil when MARKER is live in BUFFER."
  (and (markerp marker)
       (eq (marker-buffer marker) buffer)))

(defun codex-ide--clear-stale-marker-metadata (session key buffer)
  "Clear SESSION metadata KEY when it is not a live marker in BUFFER."
  (let ((marker (codex-ide--session-metadata-get session key)))
    (unless (or (null marker)
                (codex-ide--marker-live-in-buffer-p marker buffer))
      (codex-ide--session-metadata-put session key nil))))

(defun codex-ide--active-prompt-render-cleanup-range (session)
  "Return SESSION's active prompt tail cleanup range, or nil.

This range intentionally covers the active prompt display through buffer end.
The cleanup that uses it only removes renderer-private deferred Markdown state,
so prompt-adjacent UI keeps unrelated text properties and overlay state."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (codex-ide--input-prompt-active-p session))
      (with-current-buffer buffer
        (let* ((positions
                (delq
                 nil
                 (list
                  (codex-ide--marker-position-in-buffer
                   (codex-ide--active-input-boundary-marker buffer)
                   buffer)
                  (codex-ide--marker-position-in-buffer
                   (codex-ide--session-metadata-get
                    session
                    :running-input-list-delete-start-marker)
                   buffer)
                  (codex-ide--marker-position-in-buffer
                   (codex-ide--session-metadata-get
                    session
                    :running-input-list-boundary-marker)
                   buffer)
                  (codex-ide--marker-position-in-buffer
                   (codex-ide--session-metadata-get
                    session
                    :input-display-start-marker)
                   buffer)
                  (codex-ide--marker-position-in-buffer
                   (codex-ide-session-input-prompt-start-marker session)
                   buffer)
                  (codex-ide--marker-position-in-buffer
                   (codex-ide-session-input-start-marker session)
                   buffer))))
               (start (and positions (apply #'min positions))))
          (when start
            (cons (max (point-min) (min start (point-max)))
                  (point-max))))))))

(defun codex-ide--normalize-active-prompt-markers (session)
  "Normalize active prompt markers for SESSION when their intent is clear."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (codex-ide--input-prompt-active-p session))
      (with-current-buffer buffer
        (let* ((active-boundary
                (codex-ide--session-metadata-get
                 session
                 :active-input-boundary-marker))
               (display-start
                (codex-ide--session-metadata-get
                 session
                 :input-display-start-marker))
               (input-start (codex-ide-session-input-start-marker session))
               (input-end (codex-ide--input-end-marker session))
               (display-start-pos
                (codex-ide--marker-position-in-buffer display-start buffer))
               (input-start-pos
                (codex-ide--marker-position-in-buffer input-start buffer)))
          (when (and (markerp active-boundary)
                     (eq (marker-buffer active-boundary) buffer)
                     display-start-pos
                     (> (marker-position active-boundary) display-start-pos))
            (set-marker active-boundary display-start-pos buffer))
          (when (and (markerp input-end)
                     (eq (marker-buffer input-end) buffer)
                     input-start-pos
                     (< (marker-position input-end) input-start-pos))
            (set-marker input-end input-start-pos buffer)))))))

(defun codex-ide--normalize-active-prompt-padding (session)
  "Ensure SESSION's active prompt has canonical bottom padding."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (codex-ide--input-prompt-active-p session))
      (with-current-buffer buffer
        (let ((input-end (codex-ide--input-end-marker session)))
          (when (and (codex-ide--marker-live-in-buffer-p input-end buffer)
                     (<= (marker-position input-end) (point-max))
                     (save-excursion
                       (goto-char (marker-position input-end))
                       (looking-at-p "\n*\\'")))
            (let ((newline-count
                   (save-excursion
                     (goto-char (marker-position input-end))
                     (let ((count 0))
                       (while (and (< (point) (point-max))
                                   (eq (char-after) ?\n))
                         (setq count (1+ count))
                         (forward-char))
                       count))))
              (when (< newline-count 2)
                (let ((inhibit-read-only t)
                      (restore-point (codex-ide--input-point-marker session)))
                  (save-excursion
                    (goto-char (point-max))
                    (insert
                     (propertize
                      (make-string (- 2 newline-count) ?\n)
                      'face 'codex-ide-user-prompt-face
                      'read-only t)))
                  (codex-ide--restore-input-point-marker restore-point))))))))))

(defun codex-ide--running-input-list-valid-p (session)
  "Return non-nil when SESSION's running queue list markers are canonical."
  (let* ((buffer (and session (codex-ide-session-buffer session)))
         (delete-start
          (codex-ide--session-metadata-get
           session
           :running-input-list-delete-start-marker))
         (boundary
          (codex-ide--session-metadata-get
           session
           :running-input-list-boundary-marker))
         (end
          (codex-ide--session-metadata-get
           session
           :running-input-list-end-marker))
         (display-start
          (codex-ide--session-metadata-get
           session
           :input-display-start-marker)))
    (and (buffer-live-p buffer)
         (codex-ide--marker-live-in-buffer-p delete-start buffer)
         (codex-ide--marker-live-in-buffer-p boundary buffer)
         (codex-ide--marker-live-in-buffer-p end buffer)
         (codex-ide--marker-live-in-buffer-p display-start buffer)
         (<= (marker-position boundary)
             (marker-position end))
         (<= (marker-position end)
             (marker-position display-start)))))

(defun codex-ide--normalize-running-input-tail (session)
  "Normalize safe SESSION running queue marker state.

This only performs metadata cleanup that is safe during transaction finalizers.
Structural queue list rebuild/delete work belongs to lifecycle helpers, because
those helpers temporarily hold stale prompt/list metadata while they mutate the
tail."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (buffer-live-p buffer)
      (dolist (key '(:running-input-list-delete-start-marker
                     :running-input-list-boundary-marker
                     :running-input-list-end-marker))
        (codex-ide--clear-stale-marker-metadata session key buffer)))))

(defun codex-ide--normalize-pending-output-tail (session)
  "Normalize SESSION's pending-output prompt-help state."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (buffer-live-p buffer)
      (when (and (not (codex-ide--input-prompt-active-p session))
                 (codex-ide--session-metadata-get
                  session
                  :pending-output-indicator-text))
        (codex-ide--session-metadata-put
         session
         :pending-output-indicator-text
         nil)))))

(defun codex-ide--normalize-transcript-boundaries (session)
  "Normalize active prompt and running-list boundary relationships."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (codex-ide--input-prompt-active-p session))
      (with-current-buffer buffer
        (let* ((active-boundary
                (codex-ide--active-input-boundary-marker buffer))
               (display-start
                (codex-ide--session-metadata-get
                 session
                 :input-display-start-marker))
               (running-end
                (codex-ide--session-metadata-get
                 session
                 :running-input-list-end-marker))
               (display-start-pos
                (codex-ide--marker-position-in-buffer display-start buffer)))
          (when (and (codex-ide--marker-live-in-buffer-p active-boundary buffer)
                     display-start-pos
                     (> (marker-position active-boundary) display-start-pos))
            (set-marker active-boundary display-start-pos buffer))
          (when (and (codex-ide--queued-prompt-p session)
                     (codex-ide--marker-live-in-buffer-p active-boundary buffer)
                     (codex-ide--marker-live-in-buffer-p running-end buffer)
                     (< (marker-position active-boundary)
                        (marker-position running-end)))
            (set-marker active-boundary
                        (marker-position running-end)
                        buffer)))))))

(defun codex-ide--normalize-transcript-tail (session)
  "Leave SESSION's transcript tail in a canonical transaction-safe state.

This is the transcript transaction postcondition.  The finalizer owns cheap
tail invariants that must hold after any render mutation: active prompt marker
ordering, existing running queue marker relationships, pending-output prompt
help metadata, bottom padding, active-boundary placement, and renderer-private
transient property cleanup.  Lifecycle-specific code still owns semantic and
structural changes such as which queued prompts exist, whether a running queue
list should be created or deleted, or whether an approval is pending."
  (when (and session
             (buffer-live-p (codex-ide-session-buffer session)))
    (codex-ide--normalize-pending-output-tail session)
    (codex-ide--normalize-running-input-tail session)
    (when (codex-ide--input-prompt-active-p session)
      (codex-ide--normalize-active-prompt-markers session)
      (codex-ide--normalize-transcript-boundaries session)
      (codex-ide--ensure-active-input-prompt-spacing session)
      (codex-ide--normalize-active-prompt-padding session)
      (when-let* ((range (codex-ide--active-prompt-render-cleanup-range session)))
        (let ((inhibit-read-only t))
          (codex-ide-renderer-clear-streaming-deferred-markdown
           (car range)
           (cdr range))))
      (codex-ide--refresh-input-placeholder session))))

(defun codex-ide--finalize-transcript-render-transaction (context)
  "Finalize transcript render CONTEXT by normalizing transcript tail state."
  (when (codex-ide-transcript-render-context-p context)
    (let* ((buffer (codex-ide-transcript-render-context-buffer context))
           (session (or (codex-ide-transcript-render-context-session context)
                        (codex-ide--session-for-buffer buffer))))
      (when (and session
                 (buffer-live-p buffer)
                 (eq (codex-ide-session-buffer session) buffer))
        (with-current-buffer buffer
          (codex-ide--without-undo-recording
           (let ((inhibit-read-only t))
             (codex-ide--normalize-transcript-tail session))))))))

(defun codex-ide--transcript-insertion-position (buffer)
  "Return the insertion point for appended transcript text in BUFFER."
  (or (codex-ide--append-boundary-position buffer)
      (codex-ide--active-input-boundary-position buffer)
      (point-max)))

(defun codex-ide--input-point-marker (session)
  "Return a marker preserving point when it is inside SESSION's input."
  (let ((buffer (and session (codex-ide-session-buffer session)))
        (prompt-start (and session
                           (codex-ide-session-input-prompt-start-marker session)))
        (input-end (and session (codex-ide--input-end-position session))))
    (when (and (buffer-live-p buffer)
               (eq (current-buffer) buffer)
               (codex-ide--input-prompt-active-p session)
               (markerp prompt-start)
               (eq (marker-buffer prompt-start) buffer)
               input-end
               (or (and (>= (point) (marker-position prompt-start))
                        (<= (point) input-end))
                   (= (point) (point-max))))
      (copy-marker (min (point) input-end)))))

(defun codex-ide--restore-input-point-marker (marker)
  "Restore point to MARKER and clear it."
  (when (markerp marker)
    (when (marker-buffer marker)
      (goto-char marker))
    (set-marker marker nil)))

(defun codex-ide--transcript-window-follows-anchor-p (window anchor)
  "Return non-nil when WINDOW is already following transcript ANCHOR."
  (let ((anchor-pos (and anchor
                         (if (markerp anchor)
                             (marker-position anchor)
                           anchor)))
        (buffer-end (point-max))
        (window-point-pos (window-point window))
        (window-start-pos (window-start window))
        (window-end-pos (window-end window t))
        (tail-follow-suspended (window-parameter
                                window
                                'codex-ide-tail-follow-suspended)))
    (and (window-live-p window)
         (eq (window-buffer window) (current-buffer))
         (not tail-follow-suspended)
         (or (>= window-point-pos anchor-pos)
             (>= window-end-pos anchor-pos)
	     (and (>= window-end-pos buffer-end)
	          (> window-point-pos window-start-pos))))))

(defun codex-ide--transcript-tail-point-position ()
  "Return the point position to use when following the transcript tail."
  (let ((session (codex-ide--session-for-buffer (current-buffer))))
    (if (and session (codex-ide--input-prompt-active-p session))
        (codex-ide--input-end-position session)
      (point-max))))

(defun codex-ide--input-edit-point-position (point-pos)
  "Return POINT-POS when it is an active input edit position.
When point is at the active input end, return nil so transcript tail following
can keep using the current tail position."
  (let ((session (codex-ide--session-for-buffer (current-buffer))))
    (when (and session (codex-ide--input-prompt-active-p session))
      (let ((input-start (codex-ide-session-input-start-marker session))
            (input-end (codex-ide--input-end-position session)))
        (when (and (markerp input-start)
                   (eq (marker-buffer input-start) (current-buffer))
                   (>= point-pos (marker-position input-start))
                   (< point-pos input-end))
          point-pos)))))

(defun codex-ide--capture-transcript-window-positions (&optional anchor)
  "Capture current-buffer window positions relative to transcript ANCHOR."
  (mapcar
   (lambda (window)
     (list :window window
           :follow-anchor
           (and codex-ide--preserve-transcript-window-follow-anchor
                (codex-ide--transcript-window-follows-anchor-p window anchor))
           :start-marker (copy-marker (window-start window))
           :point-marker (copy-marker (window-point window))))
   (get-buffer-window-list (current-buffer) nil t)))

(defun codex-ide--restore-transcript-window-positions (states)
  "Restore transcript window positions recorded in STATES."
  (dolist (state states)
    (let ((window (plist-get state :window))
          (follow-anchor (plist-get state :follow-anchor))
          (start-marker (plist-get state :start-marker))
          (point-marker (plist-get state :point-marker))
          (tail-pos (codex-ide--transcript-tail-point-position)))
      (unwind-protect
          (when (and (window-live-p window)
                     (eq (window-buffer window) (current-buffer))
                     (markerp point-marker)
                     (marker-buffer point-marker))
            (let ((point-pos (marker-position point-marker)))
              (if follow-anchor
	          (set-window-point
                   window
                   (or (codex-ide--input-edit-point-position point-pos)
                       tail-pos))
	        (when (and (markerp start-marker)
	                   (marker-buffer start-marker))
	          (set-window-start window (marker-position start-marker) t))
	        (let ((input-end (let ((session (codex-ide--session-for-buffer
	                                         (current-buffer))))
	                           (and session
	                                (codex-ide--input-prompt-active-p session)
	                                (codex-ide--input-end-position session)))))
	          (set-window-point
	           window
	           (if (and input-end (> point-pos input-end))
	               input-end
	             point-pos))))))
        (when (markerp start-marker)
          (set-marker start-marker nil))
        (when (markerp point-marker)
          (set-marker point-marker nil))))))

(defmacro codex-ide--maybe-save-transcript-position (anchor &rest body)
  "Run BODY while preserving non-following transcript windows around ANCHOR."
  (declare (indent 1) (debug (form body)))
  `(let ((window-states
          (codex-ide--capture-transcript-window-positions ,anchor)))
     (unwind-protect
         (progn ,@body)
       (codex-ide--restore-transcript-window-positions window-states))))

(defun codex-ide--ensure-active-input-prompt-spacing (session)
  "Ensure SESSION's live prompt is separated from preceding output."
  (let ((buffer (codex-ide-session-buffer session))
        (boundary (codex-ide--session-metadata-get
                   session
                   :active-input-boundary-marker))
        (display-start (codex-ide--session-metadata-get
                        session
                        :input-display-start-marker)))
    (when (and (buffer-live-p buffer)
               (markerp boundary)
               (markerp display-start)
               (eq (marker-buffer boundary) buffer)
               (eq (marker-buffer display-start) buffer)
               (< (marker-position boundary)
                  (marker-position display-start)))
      (with-current-buffer buffer
        (codex-ide--without-undo-recording
         (let* ((inhibit-read-only t)
	        (restore-point (codex-ide--input-point-marker session))
	        (newline-count 0)
	        (insert-start nil))
	   (save-excursion
	     (goto-char (marker-position display-start))
	     (while (and (> (point) (point-min))
	                 (eq (char-before) ?\n))
	       (setq newline-count (1+ newline-count))
               (backward-char)))
           (when (< newline-count 2)
             (goto-char (marker-position boundary))
             (setq insert-start (point))
             (codex-ide-renderer-insert-read-only-newlines
              (- 2 newline-count))
             (codex-ide--freeze-region insert-start (point)))
           (codex-ide--restore-input-point-marker restore-point)))))))

(defun codex-ide--advance-active-boundary-after (buffer marker)
  "Move BUFFER's active prompt and append boundaries after MARKER when needed."
  (unless (codex-ide--local-transcript-insertion-p)
    (when-let* ((active-boundary (codex-ide--active-input-boundary-marker buffer)))
      (when (and (markerp marker)
                 (eq (marker-buffer marker) buffer)
                 (<= (marker-position active-boundary)
                     (marker-position marker)))
        (set-marker active-boundary (marker-position marker))))
    (when-let* ((append-boundary (codex-ide--append-boundary-marker buffer)))
      (when (and (markerp marker)
                 (eq (marker-buffer marker) buffer)
                 (<= (marker-position append-boundary)
                     (marker-position marker)))
        (set-marker append-boundary (marker-position marker))))))

(defun codex-ide--advance-append-boundary-after (buffer insertion-position end)
  "Move BUFFER's append boundary to END after inserting at INSERTION-POSITION."
  (unless (codex-ide--local-transcript-insertion-p)
    (when-let* ((append-boundary (codex-ide--append-boundary-marker buffer)))
      (when (= insertion-position (marker-position append-boundary))
        (set-marker append-boundary end)))))

(defun codex-ide--finish-transcript-append
    (buffer insertion-position end &optional active-boundary
            advance-active-boundary spacing-session)
  "Finalize transcript append bookkeeping in BUFFER.
Move the append boundary from INSERTION-POSITION to END.  When
ADVANCE-ACTIVE-BOUNDARY is non-nil, move ACTIVE-BOUNDARY to END and refresh
SPACING-SESSION's active prompt spacing.  Record the resulting end in the
current render context."
  (codex-ide--advance-append-boundary-after buffer insertion-position end)
  (when advance-active-boundary
    (set-marker active-boundary end)
    (when spacing-session
      (codex-ide--ensure-active-input-prompt-spacing spacing-session)))
  (codex-ide--transcript-render-context-note-position
   (if (and advance-active-boundary
            (markerp active-boundary)
            (marker-buffer active-boundary))
       (marker-position active-boundary)
     end)))

(defun codex-ide--append-to-buffer (buffer text &optional face properties)
  "Append TEXT to BUFFER as read-only transcript text.
When FACE is non-nil, apply it to the inserted text.
When PROPERTIES is non-nil, it should be a property list applied to the
inserted text."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (moving (and (= (point) (point-max)) (not restore-point)))
             (active-boundary (codex-ide--active-input-boundary-marker buffer))
             (insertion-position (codex-ide--transcript-insertion-position buffer))
             (advance-active-boundary
              (and active-boundary
                   (= insertion-position (marker-position active-boundary)))))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           text
           :insertion-point insertion-position
           :face face
           :properties properties
           :restore-point restore-point
           :preserve-point t
           :move-point-to-end moving
           :after-insert
           (lambda (_start end inserted-at)
             (codex-ide--finish-transcript-append
              buffer
              inserted-at
              end
              active-boundary
              advance-active-boundary
              session)))))))))

(defun codex-ide--append-status-block-to-buffer (buffer heading details)
  "Append a status block with HEADING and DETAILS to BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (active-boundary (codex-ide--active-input-boundary-marker buffer))
             (insertion-position (codex-ide--transcript-insertion-position buffer))
             (advance-active-boundary
              (and active-boundary
                   (= insertion-position (marker-position active-boundary)))))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           ""
           :insertion-point insertion-position
           :restore-point restore-point
           :preserve-point t
           :after-insert
           (lambda (_start _end inserted-at)
             (goto-char inserted-at)
             (let (block-range)
               (codex-ide-renderer-insert-output-spacing)
               (setq block-range
                     (codex-ide-renderer-insert-status-block
                      heading
                      details))
               (codex-ide--finish-transcript-append
                buffer
                inserted-at
                (cdr block-range)
                active-boundary
                advance-active-boundary
                session))))))))))

(defun codex-ide--append-metadata-line-to-buffer (buffer text &optional face)
  "Append a muted metadata line with TEXT to BUFFER.
When FACE is non-nil, use it for the inserted line."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (active-boundary (codex-ide--active-input-boundary-marker buffer))
             (insertion-position (codex-ide--transcript-insertion-position buffer))
             (advance-active-boundary
              (and active-boundary
                   (= insertion-position (marker-position active-boundary)))))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           ""
           :insertion-point insertion-position
           :restore-point restore-point
           :preserve-point t
           :after-insert
           (lambda (_start _end inserted-at)
             (goto-char inserted-at)
             (let (line-range)
               (codex-ide-renderer-insert-output-spacing)
               (setq line-range
                     (codex-ide-renderer-insert-metadata-line text face))
               (when (and advance-active-boundary
                          (eq (char-after (cdr line-range)) ?\n)
                          (eq (char-after (1+ (cdr line-range))) ?\n))
                 (goto-char (cdr line-range))
                 (let ((inhibit-read-only t))
                   (delete-char 1))
                 (setcdr line-range (point)))
               (codex-ide--finish-transcript-append
                buffer
                inserted-at
                (cdr line-range)
                active-boundary
                advance-active-boundary))))))))))

(defun codex-ide--append-agent-text (buffer text &optional face properties)
  "Append agent-originated TEXT to BUFFER with FACE and PROPERTIES."
  (codex-ide--append-to-buffer
   buffer
   text
   face
   (append properties (codex-ide--current-agent-text-properties))))

(defun codex-ide--append-item-detail-text (buffer text &optional face properties)
  "Append semantic item detail TEXT to BUFFER.
FACE defaults to `codex-ide-item-detail-face'."
  (when (buffer-live-p buffer)
    (if-let* ((marker (codex-ide--item-detail-target-marker buffer)))
        (codex-ide--insert-item-detail-text-at-marker
         buffer
         marker
         text
         face
         properties)
      (codex-ide--append-agent-text
       buffer
       text
       (or face 'codex-ide-item-detail-face)
       (with-current-buffer buffer
         (codex-ide--item-detail-text-properties properties))))))

(defun codex-ide--insert-item-detail-text-at-marker
    (buffer marker text &optional face properties)
  "Insert semantic item detail TEXT in BUFFER at MARKER.
Move MARKER after the inserted text."
  (when (buffer-live-p buffer)
    (codex-ide--insert-agent-text-at-marker
     buffer
     marker
     text
     (or face 'codex-ide-item-detail-face)
     (with-current-buffer buffer
       (codex-ide--item-detail-text-properties properties)))))

(defun codex-ide--item-detail-target-marker (buffer)
  "Return the active item detail insertion marker for BUFFER, if any."
  (and (markerp codex-ide--current-item-detail-marker)
       (eq (marker-buffer codex-ide--current-item-detail-marker) buffer)
       codex-ide--current-item-detail-marker))

(defun codex-ide--insert-agent-text-at-marker
    (buffer marker text &optional face properties)
  "Insert agent-originated TEXT in BUFFER at MARKER.
Move MARKER after the inserted text."
  (when (and (buffer-live-p buffer)
             (markerp marker)
             (eq (marker-buffer marker) buffer)
             (stringp text)
             (not (string-empty-p text)))
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (moving (and (= (point) (point-max)) (not restore-point)))
             (insertion-position (marker-position marker)))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           text
           :insertion-point insertion-position
           :face face
           :properties (append properties
                               (codex-ide--current-agent-text-properties))
           :restore-point restore-point
           :preserve-point t
           :move-point-to-end moving
           :after-insert
           (lambda (_start end _inserted-at)
             (set-marker marker end)
             (codex-ide--advance-active-boundary-after buffer marker)
             (when session
               (codex-ide--ensure-active-input-prompt-spacing session))
             (codex-ide--transcript-render-context-note-position
              (marker-position marker))))))))))

(defun codex-ide--append-item-detail-footer (buffer)
  "Append a compact-hideable item detail footer to BUFFER.
Return a marker before the footer.  Later item details should be inserted at
the returned marker so the footer remains the final detail character."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((marker nil))
        (when-let* ((range
                     (codex-ide--append-item-detail-text
                      buffer
                      "\n"
                      'codex-ide-item-detail-face)))
          (setq marker (copy-marker (car range) t)))
        marker))))

(defun codex-ide--ensure-output-spacing (buffer)
  "Ensure BUFFER is ready for a new rendered output block."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (active-boundary (codex-ide--active-input-boundary-marker buffer))
             (insertion-position (codex-ide--transcript-insertion-position buffer))
             (advance-active-boundary
              (and active-boundary
                   (= insertion-position (marker-position active-boundary)))))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           ""
           :insertion-point insertion-position
           :restore-point restore-point
           :preserve-point t
           :after-insert
           (lambda (_start _end inserted-at)
             (goto-char inserted-at)
             (let ((range (codex-ide-renderer-insert-output-spacing)))
               (codex-ide--finish-transcript-append
                buffer
                inserted-at
                (cdr range)
                active-boundary
                advance-active-boundary))))))))))

(defun codex-ide--append-output-separator (buffer)
  "Append a transcript separator rule to BUFFER."
  (codex-ide--append-agent-text
   buffer
   (codex-ide-renderer-output-separator-string)
   'codex-ide-output-separator-face))

(defun codex-ide--append-restored-transcript-separator (buffer)
  "Append the restored-history boundary separator to BUFFER."
  (codex-ide--append-agent-text
   buffer
   (concat "\n" (codex-ide-renderer-restored-transcript-separator-string))
   'codex-ide-output-separator-face)
  (codex-ide--append-to-buffer buffer "\n"))

(defun codex-ide--insert-pending-output-indicator (session &optional text)
  "Show a temporary pending-output indicator in SESSION's prompt help."
  (codex-ide--session-metadata-put
   session
   :pending-output-indicator-text
   (string-trim-right (or text "Working...\n")))
  (codex-ide--refresh-input-placeholder session))

(defun codex-ide--clear-pending-output-indicator (session)
  "Remove SESSION's pending-output indicator, if it is still present."
  (codex-ide--session-metadata-put
   session
   :pending-output-indicator-text
   nil)
  (codex-ide--refresh-input-placeholder session))

(defun codex-ide--replace-pending-output-indicator (session text)
  "Replace SESSION's temporary pending-output indicator with TEXT."
  (codex-ide--insert-pending-output-indicator session text))

(defun codex-ide--status-pending-output-indicator-p (status)
  "Return non-nil when STATUS should show pending output help."
  (member (downcase (or status ""))
          '("running" "submitted" "starting")))

(defun codex-ide--sync-pending-output-indicator-for-status (session status)
  "Refresh SESSION's pending-output prompt help for STATUS."
  (cond
   ((codex-ide--status-pending-output-indicator-p status)
    (unless (or (codex-ide-session-current-turn-id session)
                (codex-ide-session-output-prefix-inserted session)
                (codex-ide--session-metadata-get
                 session
                 :pending-output-indicator-text))
      (codex-ide--insert-pending-output-indicator session)))
   ((member (downcase (or status ""))
            '("idle" "error" "finished" "killed" "disconnected"))
    (codex-ide--clear-pending-output-indicator session))
   (t
    (codex-ide--refresh-input-placeholder session))))

(defun codex-ide--delete-input-overlay (session)
  "Delete the active input overlay for SESSION, if any."
  (codex-ide--delete-input-placeholder-overlay session)
  (codex-ide--delete-pending-local-images-overlay session)
  (when-let* ((overlay (codex-ide-session-input-overlay session)))
    (delete-overlay overlay)
    (setf (codex-ide-session-input-overlay session) nil)))

(defun codex-ide--delete-input-placeholder-overlay (session)
  "Delete SESSION's active input placeholder overlay, if any."
  (codex-ide--stop-input-placeholder-animation session)
  (when-let* ((overlay (codex-ide--session-metadata-get
			session
			:input-placeholder-overlay)))
    (delete-overlay overlay)
    (codex-ide--session-metadata-put
     session
     :input-placeholder-overlay
     nil)))

(defun codex-ide--input-placeholder-text (&optional session)
  "Return the placeholder text for SESSION's current prompt state."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (if-let* ((status-text
             (and session
                  (codex-ide--session-metadata-get
                   session
                   :pending-output-indicator-text))))
      status-text
    (if (and session
             (or (codex-ide-session-current-turn-id session)
                 (codex-ide-session-output-prefix-inserted session)))
        (let* ((status (downcase (or (codex-ide-session-status session) "")))
               (text (or (alist-get status
                                    codex-ide-status-placeholder-text-alist
                                    nil
                                    nil
                                    #'string=)
                         codex-ide-steering-placeholder-text)))
          (if (string= status "approval")
              (codex-ide--approval-placeholder-text session text)
            text))
      (or (and session
               (functionp codex-ide-loop-session-placeholder-function)
               (funcall codex-ide-loop-session-placeholder-function session))
          codex-ide-prompt-placeholder-text))))

(defconst codex-ide--input-placeholder-ellipsis-frames
  '("." ".." "..." "")
  "Display frames for animated busy prompt help ellipses.")

(defun codex-ide--input-placeholder-animation-enabled-p ()
  "Return non-nil when busy prompt help ellipsis animation is enabled."
  (and (numberp codex-ide-placeholder-ellipsis-animation-interval)
       (> codex-ide-placeholder-ellipsis-animation-interval 0)))

(defun codex-ide--input-placeholder-busy-p (&optional session)
  "Return non-nil when SESSION's prompt help represents active work."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (and session
       (or (codex-ide-session-current-turn-id session)
           (codex-ide-session-output-prefix-inserted session)
           (codex-ide--session-metadata-get
            session
            :pending-output-indicator-text))))

(defun codex-ide--input-placeholder-animated-text (session text)
  "Return TEXT with its trailing ellipsis frame applied for SESSION."
  (if-let* ((frame (and (codex-ide--input-placeholder-busy-p session)
			(string-suffix-p "..." text)
			(codex-ide--session-metadata-get
                         session
                         :input-placeholder-ellipsis-frame))))
      (concat (substring text 0 -3)
              (nth (mod frame
                        (length codex-ide--input-placeholder-ellipsis-frames))
                   codex-ide--input-placeholder-ellipsis-frames))
    text))

(defun codex-ide--input-placeholder-display-string (&optional session)
  "Return the propertized placeholder display string for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((text (propertize
               (codex-ide--input-placeholder-animated-text
                session
                (codex-ide--input-placeholder-text session))
               'face
               'codex-ide-prompt-placeholder-face)))
    (unless (string-empty-p text)
      (add-text-properties 0 1 '(cursor t) text))
    text))

(defun codex-ide--input-placeholder-visible-p (&optional session)
  "Return non-nil when SESSION's input placeholder should be visible."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (and (codex-ide--input-prompt-active-p session)
       (not (codex-ide--pending-local-images session))
       (codex-ide--current-input-empty-p session)))

(defun codex-ide--current-input-empty-p (&optional session)
  "Return non-nil when SESSION's editable input contains no characters."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session)))
        (marker (and session (codex-ide-session-input-start-marker session))))
    (and (buffer-live-p buffer)
         (markerp marker)
         (eq (marker-buffer marker) buffer)
         (with-current-buffer buffer
           (= (marker-position marker)
              (codex-ide--input-end-position session))))))

(defun codex-ide--input-placeholder-should-animate-p (&optional session)
  "Return non-nil when SESSION's visible prompt help should animate."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (and (buffer-live-p buffer)
         (get-buffer-window-list buffer nil t)
         (codex-ide--input-placeholder-animation-enabled-p)
         (codex-ide--input-placeholder-visible-p session)
         (codex-ide--input-placeholder-busy-p session)
         (string-suffix-p "..." (codex-ide--input-placeholder-text session)))))

(defun codex-ide--stop-input-placeholder-animation (session)
  "Stop SESSION's prompt help animation timer, if any."
  (when-let* ((timer (codex-ide--session-metadata-get
                      session
                      :input-placeholder-animation-timer)))
    (when (timerp timer)
      (cancel-timer timer)))
  (codex-ide--session-metadata-put
   session
   :input-placeholder-animation-timer
   nil)
  (codex-ide--session-metadata-put
   session
   :input-placeholder-ellipsis-frame
   nil))

(defun codex-ide--advance-input-placeholder-animation (session)
  "Advance SESSION's busy prompt help animation by one frame."
  (if (codex-ide--input-placeholder-should-animate-p session)
      (progn
        (codex-ide--session-metadata-put
         session
         :input-placeholder-ellipsis-frame
         (if-let* ((frame (codex-ide--session-metadata-get
                           session
                           :input-placeholder-ellipsis-frame)))
             (mod (1+ frame)
                  (length codex-ide--input-placeholder-ellipsis-frames))
           0))
        (codex-ide--refresh-input-placeholder session))
    (codex-ide--stop-input-placeholder-animation session)))

(defun codex-ide--ensure-input-placeholder-animation (session)
  "Ensure SESSION has a live prompt help animation timer when needed."
  (if (codex-ide--input-placeholder-should-animate-p session)
      (unless (timerp (codex-ide--session-metadata-get
                       session
                       :input-placeholder-animation-timer))
        (codex-ide--session-metadata-put
         session
         :input-placeholder-animation-timer
         (run-at-time
          codex-ide-placeholder-ellipsis-animation-interval
          codex-ide-placeholder-ellipsis-animation-interval
          #'codex-ide--advance-input-placeholder-animation
          session)))
    (codex-ide--stop-input-placeholder-animation session)))

(defun codex-ide--ensure-input-placeholder-overlay (&optional session)
  "Ensure SESSION has a display-only placeholder overlay at input start."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let* ((buffer (codex-ide-session-buffer session))
         (marker (codex-ide-session-input-start-marker session))
         (overlay (codex-ide--session-metadata-get
                   session
                   :input-placeholder-overlay)))
    (unless (and (buffer-live-p buffer)
                 (markerp marker)
                 (eq (marker-buffer marker) buffer))
      (codex-ide--delete-input-placeholder-overlay session)
      (setq overlay nil))
    (unless (and (overlayp overlay)
                 (overlay-buffer overlay))
      (when (overlayp overlay)
        (delete-overlay overlay))
      (codex-ide--session-metadata-put
       session
       :input-placeholder-overlay
       nil)
      (setq overlay nil))
    (when (and (buffer-live-p buffer)
               (markerp marker)
               (eq (marker-buffer marker) buffer)
               (not (overlayp overlay)))
      (with-current-buffer buffer
        (setq overlay (make-overlay
                       (marker-position marker)
                       (marker-position marker)
                       buffer
                       nil
                       t))
        (overlay-put overlay 'codex-ide-input-placeholder t)
        (codex-ide--session-metadata-put
         session
         :input-placeholder-overlay
         overlay)))
    (when (and (overlayp overlay)
               (buffer-live-p buffer)
               (markerp marker)
               (eq (marker-buffer marker) buffer)
               (overlay-buffer overlay))
      (move-overlay overlay
                    (marker-position marker)
                    (marker-position marker)
                    buffer))
    overlay))

(defun codex-ide--refresh-input-placeholder (&optional session)
  "Refresh SESSION's active prompt placeholder visibility and text."
  (interactive)
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (when session
    (codex-ide--ensure-input-placeholder-animation session)
    (let ((overlay (codex-ide--ensure-input-placeholder-overlay session)))
      (when (overlayp overlay)
        (overlay-put overlay 'before-string nil)
        (overlay-put
         overlay
         'after-string
         (and (codex-ide--input-placeholder-visible-p session)
              (codex-ide--input-placeholder-display-string session)))))))

(defun codex-ide--pending-local-images (&optional session)
  "Return SESSION's pending local image paths."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (and session
       (codex-ide--session-metadata-get session :pending-local-images)))

(defun codex-ide--local-image-temp-prefix (&optional session)
  "Return SESSION's stable local image temp filename prefix."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (or (codex-ide--session-metadata-get session :local-image-temp-prefix)
      (let ((prefix (file-name-nondirectory
                     (make-temp-name "codex-ide-clipboard-"))))
        (codex-ide--session-metadata-put
         session
         :local-image-temp-prefix
         prefix)
        prefix)))

(defun codex-ide--delete-session-local-image-temp-files (&optional session)
  "Delete local image temp files created for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (when-let* ((prefix (and session
                           (codex-ide--session-metadata-get
                            session
                            :local-image-temp-prefix))))
    (dolist (path (file-expand-wildcards
                   (expand-file-name
                    (concat prefix "*.png")
                    temporary-file-directory)
                   t))
      (when (and (file-regular-p path)
                 (string-prefix-p prefix (file-name-nondirectory path)))
        (ignore-errors
          (delete-file path))))))

(defun codex-ide--delete-pending-local-images-overlay (session)
  "Delete SESSION's pending local image display overlay, if any."
  (when-let* ((overlay (codex-ide--session-metadata-get
                        session
                        :pending-local-images-overlay)))
    (when (overlayp overlay)
      (delete-overlay overlay))
    (codex-ide--session-metadata-put
     session
     :pending-local-images-overlay
     nil)))

(defun codex-ide--local-image-thumbnail-image (path)
  "Return an image descriptor for local image PATH, or nil."
  (when (and codex-ide-image-thumbnail-max-height
             (integerp codex-ide-image-thumbnail-max-height)
             (> codex-ide-image-thumbnail-max-height 0)
             (stringp path)
             (file-readable-p path)
             (fboundp 'create-image))
    (ignore-errors
      (create-image path
                    nil
                    nil
                    :max-height codex-ide-image-thumbnail-max-height
                    :ascent 'center))))

(defun codex-ide--local-image-thumbnail-string (path)
  "Return a display string thumbnail for local image PATH, or nil."
  (when-let* ((image (codex-ide--local-image-thumbnail-image path)))
    (propertize
     " "
     'display image
     'help-echo (abbreviate-file-name path)
     'rear-nonsticky t)))

(defun codex-ide--pending-local-image-preview-string (index path)
  "Return a display token for pending local image PATH at INDEX."
  (let ((token (propertize
                (format "[Image #%d]" index)
                'face 'link
                'help-echo (abbreviate-file-name path))))
    (if-let* ((thumbnail (codex-ide--local-image-thumbnail-string path)))
        (concat token " " thumbnail)
      token)))

(defun codex-ide--pending-local-images-display-string (paths)
  "Return the pending image display string for PATHS."
  (when paths
    (concat
     " "
     (mapconcat
      #'identity
      (cl-loop for path in paths
               for index from 1
               collect (codex-ide--pending-local-image-preview-string
                        index
                        path))
      " "))))

(defun codex-ide--local-image-attachments-display-string (paths)
  "Return transcript attachment display text for local image PATHS."
  (when paths
    (concat
     "Attached images: "
     (mapconcat
      #'identity
      (cl-loop for path in paths
               for index from 1
               collect (codex-ide--pending-local-image-preview-string
                        index
                        path))
      " ")
     "\n")))

(defun codex-ide--insert-local-image-attachments (paths)
  "Insert transcript attachment display for local image PATHS.
Return the inserted range as a cons cell, or nil when nothing was inserted."
  (when-let* ((display (codex-ide--local-image-attachments-display-string paths)))
    (let ((start (point)))
      (insert (propertize display 'face 'codex-ide-item-detail-face))
      (cons start (point)))))

(defun codex-ide--refresh-pending-local-images-display (&optional session)
  "Refresh SESSION's pending local image display."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (when session
    (let* ((paths (codex-ide--pending-local-images session))
           (buffer (codex-ide-session-buffer session))
           (marker (codex-ide--input-end-marker session))
           (overlay (codex-ide--session-metadata-get
                     session
                     :pending-local-images-overlay)))
      (unless (and paths
                   (buffer-live-p buffer)
                   (markerp marker)
                   (eq (marker-buffer marker) buffer))
        (codex-ide--delete-pending-local-images-overlay session)
        (setq overlay nil))
      (when (and paths
                 (buffer-live-p buffer)
                 (markerp marker)
                 (eq (marker-buffer marker) buffer))
        (with-current-buffer buffer
          (unless (and (overlayp overlay)
                       (overlay-buffer overlay))
            (when (overlayp overlay)
              (delete-overlay overlay))
            (setq overlay (make-overlay
                           (marker-position marker)
                           (marker-position marker)
                           buffer
                           nil
                           t))
            (overlay-put overlay 'codex-ide-pending-local-images t)
            (codex-ide--session-metadata-put
             session
             :pending-local-images-overlay
             overlay))
          (move-overlay overlay
                        (marker-position marker)
                        (marker-position marker)
                        buffer)
          (overlay-put overlay 'after-string nil)
          (overlay-put
           overlay
           'before-string
           (codex-ide--pending-local-images-display-string paths)))))))

(defun codex-ide--add-pending-local-image (session path)
  "Attach local image PATH to SESSION's editable prompt."
  (codex-ide--session-metadata-put
   session
   :pending-local-images
   (append (codex-ide--pending-local-images session) (list path)))
  (codex-ide--refresh-pending-local-images-display session))

(defun codex-ide--clear-pending-local-images (session)
  "Clear SESSION's pending local images."
  (codex-ide--session-metadata-put session :pending-local-images nil)
  (codex-ide--delete-pending-local-images-overlay session))

(defun codex-ide--remove-last-pending-local-image (session)
  "Remove and return SESSION's last pending local image path."
  (when-let* ((paths (codex-ide--pending-local-images session)))
    (let ((removed (car (last paths)))
          (remaining (butlast paths)))
      (codex-ide--session-metadata-put
       session
       :pending-local-images
       remaining)
      (codex-ide--refresh-pending-local-images-display session)
      removed)))

(defun codex-ide--point-after-pending-local-images-token-p (session)
  "Return non-nil when point is after SESSION's pending image token."
  (and session
       (eq (current-buffer) (codex-ide-session-buffer session))
       (let ((overlay (codex-ide--session-metadata-get
                       session
                       :pending-local-images-overlay)))
         (and (overlayp overlay)
              (overlay-buffer overlay)
              (= (point) (overlay-start overlay))))))

(defun codex-ide--maybe-remove-attached-image-at-point ()
  "Remove the last pending local image when point is after its token."
  (when-let* ((session (codex-ide--session-for-buffer (current-buffer))))
    (when (and (codex-ide--point-after-pending-local-images-token-p session)
               (codex-ide--pending-local-images session))
      (let ((removed (codex-ide--remove-last-pending-local-image session)))
        (when removed
          (message "Removed attached image: %s"
                   (file-name-nondirectory removed)))
        removed))))

;;;###autoload
(defun codex-ide-delete-backward-or-remove-attached-image (&optional arg)
  "Delete backward, or remove the attached image token at point."
  (interactive "p")
  (if (and (= (or arg 1) 1)
           (codex-ide--maybe-remove-attached-image-at-point))
      nil
    (backward-delete-char-untabify (or arg 1))))

;;;###autoload
(defun codex-ide-delete-forward-or-remove-attached-image (&optional arg)
  "Delete forward, or remove the attached image token at point."
  (interactive "p")
  (if (and (= (or arg 1) 1)
           (codex-ide--maybe-remove-attached-image-at-point))
      nil
    (delete-char (or arg 1))))

(defun codex-ide--refresh-input-placeholder-after-change (&rest _args)
  "Refresh the active prompt placeholder after editable buffer changes."
  (when-let* ((session (codex-ide--session-for-buffer (current-buffer))))
    (codex-ide--refresh-input-placeholder session)))

(defun codex-ide--setup-input-placeholder-hooks ()
  "Install buffer-local hooks that keep prompt placeholder display current."
  (add-hook 'post-command-hook #'codex-ide--refresh-input-placeholder nil t)
  (add-hook 'after-change-functions
            #'codex-ide--refresh-input-placeholder-after-change
            nil
            t))

(defun codex-ide--insert-prompt-prefix ()
  "Insert a visible `> ' prompt prefix at point."
  (let ((start (point)))
    (codex-ide-renderer-insert-prompt-prefix)
    (add-text-properties
     start
     (point)
     '(read-only t
		 rear-nonsticky (read-only)
		 front-sticky (read-only)))))

(defun codex-ide--line-has-prompt-start-p (&optional pos)
  "Return non-nil when the line at POS starts a user prompt."
  (codex-ide-renderer-line-has-prompt-start-p pos))

(defun codex-ide--delete-active-input-prompt (session)
  "Delete SESSION's active editable input prompt, if any."
  (cl-labels ((clear-state
		()
		(codex-ide--delete-input-overlay session)
		(codex-ide--session-metadata-put
                 session
                 :active-input-boundary-marker
                 nil)
		(codex-ide--session-metadata-put session :input-end-marker nil)
		(codex-ide--session-metadata-put
                 session
                 :input-display-start-marker
                 nil)
		(setf (codex-ide-session-input-start-marker session) nil
                      (codex-ide-session-input-prompt-start-marker session) nil)
		(codex-ide--sync-prompt-minor-mode session)))
    (let* ((buffer (codex-ide-session-buffer session))
           (start (or (codex-ide--session-metadata-get
                       session
                       :active-input-boundary-marker)
                      (codex-ide--session-metadata-get
                       session
                       :input-display-start-marker)
                      (codex-ide-session-input-prompt-start-marker session)))
           (valid-start (and (buffer-live-p buffer)
                             (markerp start)
                             (eq (marker-buffer start) buffer))))
      (if valid-start
          (with-current-buffer buffer
            (codex-ide--without-undo-recording
             (let ((inhibit-read-only t)
                   (moving (or (= (point) (point-max))
                               (= (point)
                                  (codex-ide--input-end-position session))))
                   (delete-start (marker-position start)))
               (goto-char delete-start)
               (codex-ide--with-transcript-render-transaction (session buffer)
							      (delete-region delete-start (point-max))
							      (when moving
								(goto-char (point-max)))
							      (clear-state)))))
        (clear-state)))))

(defun codex-ide--delete-running-input-list (session)
  "Delete SESSION's rendered running queue list."
  (let ((buffer (codex-ide-session-buffer session))
        (start (codex-ide--session-metadata-get
                session
                :running-input-list-delete-start-marker))
        (boundary (codex-ide--session-metadata-get
                   session
                   :running-input-list-boundary-marker))
        (end (codex-ide--session-metadata-get
              session
              :running-input-list-end-marker)))
    (when (and (buffer-live-p buffer)
               (markerp start)
               (markerp boundary)
               (markerp end)
               (eq (marker-buffer start) buffer)
               (eq (marker-buffer boundary) buffer)
               (eq (marker-buffer end) buffer))
      (with-current-buffer buffer
        (codex-ide--without-undo-recording
         (let ((inhibit-read-only t)
               (moving (= (point) (point-max))))
           (codex-ide--with-transcript-render-transaction-at
            (session buffer (marker-position boundary))
            (delete-region (marker-position boundary) (marker-position end))
            (when moving
              (goto-char (point-max))))))))
    (when (markerp start)
      (set-marker start nil))
    (when (markerp boundary)
      (set-marker boundary nil))
    (when (markerp end)
      (set-marker end nil))
    (codex-ide--session-metadata-put
     session
     :running-input-list-delete-start-marker
     nil)
    (codex-ide--session-metadata-put
     session
     :running-input-list-boundary-marker
     nil)
    (codex-ide--session-metadata-put
     session
     :running-input-list-end-marker
     nil)))

(defun codex-ide--running-list-prompt (entry)
  "Return the display prompt text for running-list ENTRY."
  (cond
   ((stringp entry) entry)
   ((and (consp entry) (plist-member entry :prompt))
    (plist-get entry :prompt))
   (t "")))

(defun codex-ide--running-list-format-prompt (prompt)
  "Return PROMPT formatted for the compact running-input list."
  (let ((text (string-trim (or prompt ""))))
    (if (string-empty-p text)
        "(empty)"
      (replace-regexp-in-string "\n" "\n     " text t t))))

(defun codex-ide--running-list-section (title prompts)
  "Return a rendered running-input list section titled TITLE for PROMPTS."
  (when prompts
    (concat
     title
     "\n"
     (mapconcat
      (lambda (indexed)
        (format "  %d. %s"
                (car indexed)
                (codex-ide--running-list-format-prompt (cdr indexed))))
      (cl-loop for prompt in prompts
               for index from 1
               collect (cons index prompt))
      "\n"))))

(defun codex-ide--running-input-list-text (session)
  "Return SESSION's visible running queue list text."
  (let* ((queued (mapcar #'codex-ide--running-list-prompt
                         (codex-ide--session-metadata-get
                          session
                          :queued-prompts)))
         (sections (delq nil
                         (list
                          (codex-ide--running-list-section
                           "Queued turns:"
                           queued)))))
    (unless (null sections)
      (concat (mapconcat #'identity sections "\n") "\n"))))

(defun codex-ide--insert-running-input-list (session)
  "Insert SESSION's running queue list above the active prompt."
  (when-let* ((text (codex-ide--running-input-list-text session)))
    (let ((buffer (codex-ide-session-buffer session)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (codex-ide--without-undo-recording
           (let ((inhibit-read-only t)
                 render-state)
             (goto-char (point-max))
             (codex-ide--with-transcript-render-transaction (session buffer)
							    (setq render-state
								  (codex-ide-renderer-insert-running-input-list text))
							    (codex-ide--freeze-region
							     (marker-position (plist-get render-state :delete-start))
							     (marker-position (plist-get render-state :end)))
							    (codex-ide--session-metadata-put
							     session
							     :running-input-list-delete-start-marker
							     (plist-get render-state :delete-start))
							    (codex-ide--session-metadata-put
							     session
							     :running-input-list-boundary-marker
							     (plist-get render-state :boundary))
							    (codex-ide--session-metadata-put
							     session
							     :running-input-list-end-marker
							     (plist-get render-state :end))))))))))

(defun codex-ide--refresh-running-input-display (&optional session draft)
  "Refresh SESSION's running steer/queue list and editable prompt.
When DRAFT is nil, preserve the current active prompt text."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((text (or draft
                  (and (codex-ide--input-prompt-active-p session)
                       (codex-ide--current-input session)))))
    (codex-ide--delete-running-input-list session)
    (when (codex-ide--input-prompt-active-p session)
      (codex-ide--delete-active-input-prompt session))
    (codex-ide--insert-running-input-list session)
    (codex-ide--insert-input-prompt session text)))

(defun codex-ide--style-user-prompt-region (start end)
  "Apply prompt styling to the user prompt region from START to END."
  (codex-ide-renderer-style-user-prompt-region start end))

(defun codex-ide--style-steering-prompt-region (start end)
  "Apply steering input styling to the region from START to END."
  (codex-ide-renderer-style-steering-prompt-region start end))

(defun codex-ide--agent-message-render-end (buffer)
  "Return the end position for rendering the current agent message in BUFFER."
  (or (codex-ide--active-input-boundary-position buffer)
      (point-max)))

(defun codex-ide--maybe-render-markdown-region
    (start end &optional allow-trailing-tables)
  "Render markdown between START and END while preserving transcript markers."
  (let ((buffer (current-buffer))
        (session (codex-ide--session-for-buffer (current-buffer))))
    (cl-labels
        ((render-region
           ()
           (let* ((active-boundary
                   (codex-ide--active-input-boundary-marker buffer))
                  (active-boundary-at-end
                   (and active-boundary
			(= (marker-position active-boundary) end)))
                  (render-end-marker
                   (and active-boundary-at-end
			(copy-marker end t))))
             (unwind-protect
                 (codex-ide--maybe-save-transcript-position
                  end
                  (prog1
                      (let ((codex-ide-renderer--markdown-table-max-width-override
                             (codex-ide-renderer-markdown-table-max-width-for-buffer
                              buffer)))
                        (codex-ide-renderer-maybe-render-markdown-region
                         start
                         end
                         allow-trailing-tables))
                    (when render-end-marker
                      (set-marker active-boundary
                                  (marker-position render-end-marker)))))
               (when render-end-marker
                 (set-marker render-end-marker nil))))))
      (if session
          (codex-ide--with-transcript-render-transaction-at
           (session buffer start)
           (render-region))
        (render-region)))))

(defun codex-ide--render-current-agent-message-markdown-streaming
    (&optional session item-id)
  "Incrementally render stream-safe markdown for SESSION's current message."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (or (null item-id)
                   (equal item-id
                          (codex-ide-session-current-message-item-id session))))
      (when-let* ((message-start
                   (codex-ide-session-current-message-start-marker session)))
        (when (eq (marker-buffer message-start) buffer)
          (with-current-buffer buffer
            (let ((render-start-marker
                   (or (codex-ide--session-metadata-get
                        session
                        :agent-message-stream-render-start-marker)
                       (codex-ide--session-metadata-put
                        session
                        :agent-message-stream-render-start-marker
                        (copy-marker message-start)))))
              (let* ((message-end (codex-ide--agent-message-render-end buffer))
                     (active-boundary
                      (codex-ide--active-input-boundary-marker buffer))
                     (render-end-marker
                      (and active-boundary
                           (= (marker-position active-boundary) message-end)
                           (copy-marker message-end t))))
                (codex-ide--with-transcript-render-transaction-at
                 (session buffer (marker-position render-start-marker))
                 (unwind-protect
                     (let ((codex-ide-renderer--markdown-table-max-width-override
                            (codex-ide-renderer-markdown-table-max-width-for-buffer
                             buffer)))
                       (prog1
                           (codex-ide-renderer-render-markdown-streaming
                            (marker-position message-start)
                            message-end
                            render-start-marker)
                         (codex-ide--transcript-render-context-note-position
                          (codex-ide--agent-message-render-end buffer))))
                   (when render-end-marker
                     (set-marker active-boundary
                                 (marker-position render-end-marker))
                     (set-marker render-end-marker nil))))))))))))

(defun codex-ide--insert-input-prompt (&optional session initial-text)
  "Insert a writable `>' prompt for SESSION.
Optionally seed it with INITIAL-TEXT."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (codex-ide--without-undo-recording
         (let ((inhibit-read-only t)
               (moving (= (point) (point-max)))
               render-state
               display-start)
           (goto-char (point-max))
           (codex-ide--with-transcript-render-transaction (session buffer)
							  (setq render-state
								(codex-ide-renderer-insert-input-prompt
								 initial-text
								 (or (codex-ide-session-current-turn-id session)
								     (codex-ide-session-output-prefix-inserted session))))
							  (setq display-start
								(copy-marker
								 (marker-position
								  (plist-get render-state :prompt-start))))
							  (goto-char (plist-get render-state :prompt-start))
							  (codex-ide-renderer-insert-user-prompt-top-padding)
							  (set-marker (plist-get render-state :prompt-start) (point))
							  (codex-ide--session-metadata-put
							   session
							   :input-display-start-marker
							   display-start)
							  (goto-char (point-max))
							  (codex-ide--freeze-region
							   (marker-position (plist-get render-state :transcript-start))
							   (marker-position (codex-ide--session-metadata-get
									     session
									     :input-display-start-marker)))
							  (codex-ide--delete-input-overlay session)
							  (codex-ide--session-metadata-put
							   session
							   :active-input-boundary-marker
							   (or (plist-get render-state :active-boundary)
							       display-start))
							  (setf (codex-ide-session-input-prompt-start-marker session)
								(plist-get render-state :prompt-start))
							  (setf (codex-ide-session-input-start-marker session)
								(plist-get render-state :input-start))
							  (let ((input-end-pos (point)))
							    (codex-ide-renderer-insert-user-prompt-bottom-padding)
							    (codex-ide--session-metadata-put
							     session
							     :input-end-marker
							     (copy-marker input-end-pos t))
							    (goto-char input-end-pos))
							  (codex-ide--reset-prompt-history-navigation session)
							  (codex-ide--make-region-writable
							   (marker-position (codex-ide-session-input-start-marker session))
							   (codex-ide--input-end-position session))
							  (let ((overlay (make-overlay
									  (marker-position
									   (codex-ide-session-input-start-marker session))
									  (point-max)
									  buffer
									  nil
									  t)))
							    (overlay-put overlay 'face 'codex-ide-user-prompt-face)
							    (overlay-put overlay 'field 'codex-ide-active-input)
							    (overlay-put overlay 'read-only nil)
							    (setf (codex-ide-session-input-overlay session) overlay))
							  (codex-ide--setup-input-placeholder-hooks)
							  (codex-ide--refresh-input-placeholder session)
							  (codex-ide--refresh-pending-local-images-display session)
							  (when moving
							    (goto-char (codex-ide--input-end-position session)))
							  (codex-ide--sync-prompt-minor-mode session))))
        (codex-ide--discard-buffer-undo-history)))))

(defun codex-ide--insert-context-summary (text &optional prompt-kind)
  "Insert context summary TEXT after the prompt.
When PROMPT-KIND is `steering', indent it under the steering block."
  (cond
   ((eq prompt-kind 'steering)
    (codex-ide-renderer-insert-steering-context-summary text))
   ((bolp)
    (let ((start (point)))
      (insert (propertize text 'face 'codex-ide-item-detail-face))
      (cons start (point))))
   (t
    (codex-ide-renderer-insert-context-summary text))))

(defun codex-ide--freeze-active-input-prompt
    (&optional session context-summary prompt-kind local-images)
  "Freeze SESSION's active input prompt as submitted transcript text.
When CONTEXT-SUMMARY is non-nil, insert it beneath the prompt.
When PROMPT-KIND is `steering', render it as nested steering input.
When LOCAL-IMAGES is non-nil, render them as submitted attachments."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((buffer (codex-ide-session-buffer session)))
    (unless (codex-ide--input-prompt-active-p session)
      (user-error "No editable Codex prompt in this buffer"))
    (with-current-buffer buffer
      (codex-ide--without-undo-recording
       (let* ((inhibit-read-only t)
              (transaction-position
               (or (codex-ide--marker-position-in-buffer
                    (codex-ide--session-metadata-get
                     session
                     :input-display-start-marker)
                    buffer)
                   (codex-ide--marker-position-in-buffer
                    (codex-ide-session-input-prompt-start-marker session)
                    buffer)
                   (point-max)))
              context-start
              steering-body-start
              steering-prompt-start)
         (codex-ide--with-transcript-render-transaction-at
          (session buffer transaction-position)
          (codex-ide--delete-running-input-list session)
          (when-let* ((start (codex-ide-session-input-prompt-start-marker
                              session)))
            (let ((display-start (or (codex-ide--session-metadata-get
                                      session
                                      :input-display-start-marker)
                                     start))
                  (input-start (codex-ide-session-input-start-marker session)))
              (if (eq prompt-kind 'steering)
                  (progn
                    (codex-ide--style-steering-prompt-region
                     display-start
                     (point-max))
                    (when (markerp input-start)
                      (let* ((prompt-start-pos (marker-position start))
                             (input-start-pos (marker-position input-start))
                             (input-end-pos
                              (codex-ide--input-end-position session))
                             (body-start
                              (codex-ide-renderer-replace-prompt-with-steering
                               prompt-start-pos
                               input-start-pos
                               input-end-pos)))
                        (setq steering-body-start body-start
                              steering-prompt-start prompt-start-pos)
                        (set-marker input-start body-start)
                        (codex-ide-renderer-style-steering-prompt-display
                         prompt-start-pos
                         body-start
                         (codex-ide--input-end-position session)))))
                (codex-ide--style-user-prompt-region start (point-max)))
              (codex-ide--freeze-region display-start (point-max))
              (when (and steering-prompt-start steering-body-start)
                (codex-ide-renderer-style-steering-prompt-display
                 steering-prompt-start
                 steering-body-start
                 (codex-ide--input-end-position session))))
            (when local-images
              (goto-char (point-max))
              (when-let* ((range (codex-ide--insert-local-image-attachments
                                  local-images)))
                (codex-ide--freeze-region (car range) (cdr range))))
            (when context-summary
              (goto-char (point-max))
              (let ((range (codex-ide--insert-context-summary
                            context-summary
                            prompt-kind)))
                (setq context-start (car range))
                (codex-ide--freeze-region context-start (cdr range))))
            (when (and steering-prompt-start steering-body-start)
              (codex-ide-renderer-style-steering-prompt-display
               steering-prompt-start
               steering-body-start
               (codex-ide--input-end-position session)))))
         (codex-ide--delete-input-overlay session)
         (codex-ide--session-metadata-put
          session
          :active-input-boundary-marker
          nil)
         (codex-ide--session-metadata-put
          session
          :input-display-start-marker
          nil)
         (codex-ide--session-metadata-put session :input-end-marker nil)
         (codex-ide--sync-prompt-minor-mode session)
         (codex-ide--transcript-render-context-note-position
          (point-max)))))
    (codex-ide--discard-buffer-undo-history)))

(defun codex-ide--input-prompt-active-p (&optional session)
  "Return non-nil when SESSION currently has an editable input prompt."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session)))
        (overlay (and session (codex-ide-session-input-overlay session)))
        (marker (and session (codex-ide-session-input-start-marker session))))
    (and (buffer-live-p buffer)
         (overlayp overlay)
         (eq (overlay-buffer overlay) buffer)
         (markerp marker)
         (eq (marker-buffer marker) buffer))))

(defun codex-ide--ensure-input-prompt (&optional session initial-text)
  "Insert an editable prompt for SESSION when one is not already active.
When INITIAL-TEXT is non-nil, seed a newly inserted prompt with it."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (when (and (string= (codex-ide-session-status session) "idle")
             (not (codex-ide-session-current-turn-id session))
             (not (codex-ide-session-output-prefix-inserted session))
             (not (codex-ide--input-prompt-active-p session)))
    (codex-ide--insert-input-prompt session initial-text)))

(defun codex-ide--current-input (&optional session)
  "Return the current editable input text for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((buffer (codex-ide-session-buffer session))
        (marker (codex-ide-session-input-start-marker session)))
    (unless (and (buffer-live-p buffer) marker)
      "")
    (with-current-buffer buffer
      (string-trim-right
       (buffer-substring-no-properties
        marker
        (codex-ide--input-end-position session))))))

(defun codex-ide--replace-current-input (session text)
  "Replace SESSION's editable input region with TEXT."
  (let ((buffer (codex-ide-session-buffer session))
        (marker (codex-ide-session-input-start-marker session)))
    (unless (and (buffer-live-p buffer) marker)
      (user-error "No editable Codex prompt in this buffer"))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer (marker-position marker) :local t)
         (goto-char marker)
         (codex-ide-renderer-replace-region
          marker
          (codex-ide--input-end-position session)
          text)
         (goto-char (codex-ide--input-end-position session))
         (codex-ide--refresh-input-placeholder session)
         (codex-ide--refresh-pending-local-images-display session)
         (codex-ide--transcript-render-context-note-position
          (point-max)))))))

(defun codex-ide--browse-prompt-history (direction)
  "Browse prompt history in DIRECTION for the current Codex session.
DIRECTION should be -1 for older history and 1 for newer history."
  (let* ((session (codex-ide--session-for-current-project))
         (history (or (codex-ide--project-persisted-get :prompt-history session)
                      '())))
    (unless (eq (current-buffer) (codex-ide-session-buffer session))
      (user-error "Prompt history is only available in the Codex session buffer"))
    (unless (codex-ide-session-input-start-marker session)
      (user-error "No editable Codex prompt in this buffer"))
    (unless history
      (user-error "No prompt history"))
    (let ((index (codex-ide-session-prompt-history-index session)))
      (when (null index)
        (setf (codex-ide-session-prompt-history-draft session)
              (codex-ide--current-input session)))
      (pcase direction
        (-1
         (cond
          ((null index)
           (setq index 0))
          ((>= index (1- (length history)))
           (user-error "End of prompt history"))
          (t
           (setq index (1+ index)))))
        (1
         (setq index (if (or (null index)
                             (<= index 0))
                         nil
                       (1- index)))))
      (if (null index)
          (progn
            (setf (codex-ide-session-prompt-history-index session) nil)
            (codex-ide--replace-current-input session ""))
        (setf (codex-ide-session-prompt-history-index session) index)
        (codex-ide--replace-current-input
         session
         (codex-ide-mention-decode-history
          (nth index history)
          session))))))

(defun codex-ide--goto-prompt-line (direction)
  "Move point to another user prompt line in DIRECTION.
DIRECTION should be -1 for a previous prompt line and 1 for a next prompt line."
  (let ((session (codex-ide--session-for-current-project)))
    (unless (eq (current-buffer) (codex-ide-session-buffer session))
      (user-error "Prompt-line navigation is only available in the Codex session buffer"))
    (unless (memq direction '(-1 1))
      (error "Unsupported prompt-line direction: %s" direction))
    (let* ((starts (codex-ide--prompt-line-start-positions))
           (current-index (codex-ide--prompt-line-current-index starts session))
           (target-index
            (if (and current-index
                     (< direction 0)
                     (> (point)
                        (codex-ide--prompt-line-landing-position
                         (nth current-index starts)
                         session)))
                current-index
              (if current-index
                  (+ current-index direction)
                (codex-ide--prompt-line-neighbor-index starts direction)))))
      (unless (and target-index
                   (>= target-index 0)
                   (< target-index (length starts)))
        (user-error (if (< direction 0) "First prompt" "Last prompt")))
      (codex-ide--goto-prompt-line-start (nth target-index starts) session))))

(defun codex-ide--prompt-line-start-positions ()
  "Return prompt-start line positions in the current buffer."
  (let (starts)
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (when (codex-ide--line-has-prompt-start-p)
          (push (line-beginning-position) starts))
        (forward-line 1)))
    (nreverse starts)))

(defun codex-ide--prompt-line-current-index (starts session)
  "Return the current prompt index in STARTS, or nil when between prompts."
  (let ((line-start (line-beginning-position))
        (pos (point)))
    (or (cl-position line-start starts :test #'=)
        (when (codex-ide--point-in-prompt-region-p session pos)
          (let ((index nil)
                (i 0))
            (dolist (start starts)
              (when (<= start pos)
                (setq index i))
              (setq i (1+ i)))
            index)))))

(defun codex-ide--point-in-prompt-region-p (session pos)
  "Return non-nil when POS is within a rendered or active prompt for SESSION."
  (or (when-let* ((overlay (and session
				(codex-ide-session-input-overlay session))))
        (let ((start (overlay-start overlay))
              (end (overlay-end overlay)))
          (and start end (<= start pos) (<= pos end))))
      (let* ((probe (max (point-min)
                         (min (1- (point-max)) pos)))
             (faces (ensure-list (get-text-property probe 'face))))
        (memq 'codex-ide-user-prompt-face faces))))

(defun codex-ide--prompt-line-neighbor-index (starts direction)
  "Return the neighboring prompt index in STARTS from point in DIRECTION."
  (let ((pos (point))
        (index nil)
        (i 0))
    (if (< direction 0)
        (progn
          (dolist (start starts)
            (when (< start pos)
              (setq index i))
            (setq i (1+ i)))
          index)
      (catch 'found
        (dolist (start starts)
          (when (> start pos)
            (throw 'found i))
          (setq i (1+ i)))
        nil))))

(defun codex-ide--goto-prompt-line-start (start session)
  "Move to prompt line START, landing after the prompt prefix when present."
  (goto-char (codex-ide--prompt-line-landing-position start session)))

(defun codex-ide--prompt-line-landing-position (start session)
  "Return the prompt navigation landing position for prompt line START."
  (save-excursion
    (goto-char start)
    (cond
     ((when-let* ((prompt-start (codex-ide-session-input-prompt-start-marker session))
                  (input-start (codex-ide-session-input-start-marker session)))
        (when (and (markerp prompt-start)
                   (markerp input-start)
                   (= (marker-position prompt-start) start))
          (marker-position input-start))))
     ((looking-at-p "> ")
      (+ start 2))
     (t
      start))))

(defun codex-ide--begin-turn-display
    (&optional session context-summary quiet local-images metadata-line)
  "Freeze the current prompt and show immediate pending output for SESSION.
When CONTEXT-SUMMARY is non-nil, insert it beneath the submitted prompt.
When QUIET is non-nil, do not refresh SESSION's header line.
When LOCAL-IMAGES is non-nil, render them as submitted attachments.
When METADATA-LINE is non-nil, insert it beneath the submitted prompt."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (codex-ide--without-undo-recording
         (let* ((inhibit-read-only t)
                (transaction-position
                 (or (codex-ide--marker-position-in-buffer
                      (codex-ide--session-metadata-get
                       session
                       :input-display-start-marker)
                      buffer)
                     (codex-ide--marker-position-in-buffer
                      (codex-ide-session-input-prompt-start-marker session)
                      buffer)
                     (point-max)))
                context-start
                metadata-start)
           (codex-ide--with-transcript-render-transaction-at
            (session buffer transaction-position)
            (codex-ide--delete-running-input-list session)
            (when-let* ((start (codex-ide-session-input-prompt-start-marker session)))
              (codex-ide--style-user-prompt-region start (point-max))
              (codex-ide--freeze-region start (point-max))
              (when local-images
                (goto-char (point-max))
                (when-let* ((range (codex-ide--insert-local-image-attachments
                                    local-images)))
                  (codex-ide--freeze-region (car range) (cdr range))))
              (when context-summary
                (setq context-start (point-max))
                (goto-char context-start)
                (codex-ide--insert-context-summary context-summary)
                (codex-ide--freeze-region context-start (point)))
              (when metadata-line
                (setq metadata-start (point-max))
                (goto-char metadata-start)
                (codex-ide--insert-context-summary metadata-line)
                (codex-ide--freeze-region metadata-start (point))))
            (codex-ide--delete-input-overlay session)
            (codex-ide--sync-prompt-minor-mode session)
            (when-let* ((start (codex-ide-session-input-prompt-start-marker session)))
              (if-let* ((turn-id (codex-ide-session-current-turn-id session)))
                  (codex-ide--record-turn-start session turn-id start)
                (codex-ide--set-pending-turn-start-marker
                 session
                 (copy-marker start nil))))
            (codex-ide--insert-pending-output-indicator session)
            (setf (codex-ide-session-output-prefix-inserted session) t
                  (codex-ide-session-status session) "running")
            (goto-char (point-max))
            (codex-ide--insert-input-prompt session)
            (unless quiet
              (codex-ide--update-header-line session)))))
        (codex-ide--discard-buffer-undo-history)))))

(defun codex-ide--shell-command-string (command)
  "Render COMMAND as a shell-like string."
  (cond
   ((stringp command) command)
   ((or (listp command) (vectorp command))
    (mapconcat (lambda (arg)
                 (if (stringp arg)
                     (shell-quote-argument arg)
                   (format "%s" arg)))
               (append command nil)
               " "))
   (t (format "%s" command))))

(defun codex-ide--command-argv (command)
  "Return COMMAND as an argv list when it can be parsed that way."
  (cond
   ((or (listp command) (vectorp command))
    (mapcar (lambda (arg)
              (if (stringp arg)
                  arg
                (format "%s" arg)))
            (append command nil)))
   ((stringp command)
    (codex-ide--split-shell-words command))))

(defun codex-ide--split-shell-words (command &optional mark-pipes first-word-only)
  "Split COMMAND into shell-like words.
This handles the simple quoting shapes emitted by command execution items
without interpreting shell metacharacters inside quoted strings.
With MARK-PIPES, emit the symbol `pipe' for unquoted, unescaped pipes.
With FIRST-WORD-ONLY, return at most the first token and stop scanning."
  (let ((index 0)
        (length (length command))
        quote
        escaping
        in-word
        word
        words)
    (while (and (< index length) (not (and first-word-only words)))
      (let ((char (aref command index)))
        (cond
         (escaping
          (push char word)
          (setq in-word t
                escaping nil))
         ((and quote (eq quote ?\'))
          (if (eq char quote)
              (setq quote nil)
            (push char word)))
         ((eq char ?\\)
          (setq escaping t
                in-word t))
         (quote
          (if (eq char quote)
              (setq quote nil)
            (push char word)))
         ((or (eq char ?\') (eq char ?\"))
          (setq quote char
                in-word t))
         ((memq char '(?\s ?\t ?\n))
          (when in-word
            (push (mapconcat #'char-to-string (nreverse word) "") words)
            (setq word nil
                  in-word nil)))
         ((eq char ?|)
          (when in-word
            (push (mapconcat #'char-to-string (nreverse word) "") words)
            (setq word nil
                  in-word nil))
          (push (if mark-pipes 'pipe "|") words))
         (t
          (push char word)
          (setq in-word t))))
      (setq index (1+ index)))
    (unless (or quote escaping)
      (when in-word
        (push (mapconcat #'char-to-string (nreverse word) "") words))
      (setq words (nreverse words))
      (if first-word-only (and words (list (car words))) words))))

(defun codex-ide--shell-wrapper-inner-command (argv)
  "Return the shell script from shell wrapper ARGV, or nil."
  (when (and (consp (cddr argv))
             (stringp (car argv))
             (member (file-name-nondirectory (car argv))
                     '("bash" "sh" "zsh"))
             (member (cadr argv) '("-c" "-lc")))
    (let ((inner (nth 2 argv)))
      (if (eq inner 'pipe) "|" inner))))

(defun codex-ide--display-command-string (command)
  "Return the user-facing shell command string for COMMAND."
  (or (when-let* ((argv (codex-ide--command-argv command))
                  (inner (codex-ide--shell-wrapper-inner-command argv)))
        inner)
      (codex-ide--shell-command-string command)))

(defun codex-ide--sed-print-request (argv)
  "Parse a simple `sed -n' print request from ARGV.
Return (START END FILES), or nil when ARGV does not describe one."
  (when (and (consp argv)
             (string= (file-name-nondirectory (car argv)) "sed"))
    (let ((args (cdr argv))
          quiet
          script
          files
          unsupported)
      (while args
        (let ((arg (pop args)))
          (cond
           ((member arg '("-n" "--quiet" "--silent"))
            (setq quiet t))
           ((string= arg "-e")
            (if (or script (null args))
                (setq unsupported t)
              (setq script (pop args))))
           ((and (string-prefix-p "-e" arg)
                 (> (length arg) 2))
            (if script
                (setq unsupported t)
              (setq script (substring arg 2))))
           ((string-prefix-p "-" arg)
            (setq unsupported t))
           ((not script)
            (setq script arg))
           (t
            (push arg files)))))
      (when (and quiet
                 (not unsupported)
                 (stringp script)
                 (string-match "\\`[[:space:]]*\\([0-9]+\\)\\(?:,[[:space:]]*\\([0-9]+\\)\\)?p[[:space:]]*\\'"
                               script))
        (list (string-to-number (match-string 1 script))
              (if-let* ((end (match-string 2 script)))
                  (string-to-number end)
                (string-to-number (match-string 1 script)))
              (nreverse files))))))

(defun codex-ide--nl-command-file (argv)
  "Return the file read by a simple `nl' command ARGV, or nil."
  (when (and (consp argv)
             (string= (file-name-nondirectory (car argv)) "nl"))
    (car (last (cl-remove-if (lambda (arg)
                               (string-prefix-p "-" arg))
                             (cdr argv))))))

(defun codex-ide--read-lines-summary (file start end)
  "Format a summary for reading FILE between START and END."
  (if (= start end)
      (format "Read %s (line %d)" file start)
    (format "Read %s (lines %d to %d)" file start end)))

(defun codex-ide--command-read-summary (argv words)
  "Return a semantic read summary for ARGV.
WORDS is the same token list with pipeline separators marked as symbols."
  (let ((sed-request (codex-ide--sed-print-request argv)))
    (if (and sed-request (= (length (nth 2 sed-request)) 1))
        (codex-ide--read-lines-summary
         (car (nth 2 sed-request))
         (nth 0 sed-request)
         (nth 1 sed-request))
      (when-let* ((pipe (memq 'pipe words))
                  ((not (memq 'pipe (cdr pipe))))
                  (file (codex-ide--nl-command-file (cl-ldiff words pipe)))
                  (request (codex-ide--sed-print-request (cdr pipe)))
                  ((null (nth 2 request))))
        (codex-ide--read-lines-summary file (nth 0 request) (nth 1 request))))))

(defconst codex-ide--rg-options-with-values
  '("-A" "-B" "-C" "-E" "-M" "-e" "-f" "-g" "-m" "-t" "-T"
    "--after-context" "--before-context" "--colors" "--context"
    "--context-separator" "--encoding" "--engine" "--field-context-separator"
    "--field-match-separator" "--file" "--files-from" "--glob"
    "--glob-case-insensitive" "--iglob"
    "--max-columns" "--max-count" "--max-depth" "--max-filesize"
    "--path-separator"
    "--pre" "--pre-glob" "--regexp" "--replace" "--sort"
    "--threads" "--type" "--type-add" "--type-clear" "--type-not")
  "Ripgrep options that consume the following argv element.")

(defun codex-ide--rg-executable-p (word)
  "Return non-nil when WORD names a ripgrep executable."
  (and (stringp word)
       (member (file-name-nondirectory word) '("rg" "ripgrep"))))

(defun codex-ide--rg-search-request (argv)
  "Parse a simple ripgrep search from ARGV.
Return (PATTERN PATHS), or nil when ARGV does not describe a search."
  (when (codex-ide--rg-executable-p (car argv))
    (let ((args (cdr argv))
          pattern
          paths
          literal-args)
      (while args
        (let ((arg (pop args)))
          (cond
           (literal-args
            (if pattern
                (push arg paths)
              (setq pattern arg)))
           ((string= arg "--")
            (setq literal-args t))
           ((or (string= arg "-e")
                (string= arg "--regexp"))
            (when args
              (setq pattern (pop args))))
           ((string-prefix-p "--regexp=" arg)
            (setq pattern (substring arg (length "--regexp="))))
           ((member arg codex-ide--rg-options-with-values)
            (when args
              (pop args)))
           ((and (string-prefix-p "--" arg)
                 (string-match-p "=" arg)))
           ((string-prefix-p "-" arg))
           ((not pattern)
            (setq pattern arg))
           (t
            (push arg paths)))))
      (when (and (stringp pattern)
                 (not (string-empty-p pattern)))
        (list pattern (nreverse paths))))))

(defun codex-ide--search-summary (pattern paths)
  "Format a semantic search summary for PATTERN across PATHS."
  (format "Searched %s for %s"
          (codex-ide--search-locations-summary paths)
          (codex-ide--quote-summary-string pattern)))

(defun codex-ide--quote-summary-string (value)
  "Return VALUE quoted for a summary line."
  (format "\"%s\""
          (replace-regexp-in-string "\"" "\\\\\"" (or value "") t t)))

(defun codex-ide--search-locations-summary (paths)
  "Return a human-readable location summary for PATHS."
  (let ((paths (mapcar (lambda (path)
                         (if (string= path ".")
                             "current directory"
                           path))
                       paths)))
    (cond
     ((null paths) "current directory")
     ((null (cdr paths)) (car paths))
     ((<= (length paths) 3)
      (concat (string-join (butlast paths) ", ")
              " and "
              (car (last paths))))
     (t
      (format "%d locations" (length paths))))))

(defun codex-ide--count-search-output-hits (output)
  "Return a best-effort ripgrep hit count from OUTPUT."
  (when (stringp output)
    (let* ((lines (seq-filter
                   (lambda (line) (not (string-empty-p line)))
                   (split-string output "\n")))
           (numbered-lines
            (seq-filter
             (lambda (line)
               (string-match-p "\\(?:\\`\\|:\\)[0-9]+:" line))
             lines)))
      (length (or numbered-lines lines)))))

(defun codex-ide--format-hit-count (count)
  "Return a short summary for COUNT search hits."
  (format "found %d hit%s" count (if (= count 1) "" "s")))

(defun codex-ide--command-output-trimmed-end (output)
  "Return the end index of OUTPUT after trimming trailing whitespace."
  (let ((end (length output)))
    (while (and (> end 0)
                (memq (aref output (1- end))
                      '(?\s ?\t ?\n ?\r ?\f ?\v)))
      (setq end (1- end)))
    end))

(defun codex-ide--command-output-count-newlines (output end)
  "Return the number of newline characters in OUTPUT before END."
  (let ((count 0)
        (pos 0))
    (while (< pos end)
      (when (= (aref output pos) ?\n)
        (setq count (1+ count)))
      (setq pos (1+ pos)))
    count))

(defun codex-ide--command-output-line-count (output)
  "Return the display line count for command OUTPUT."
  (cond
   ((or (null output) (string-empty-p output)) 0)
   ((= (codex-ide--command-output-trimmed-end output) 0) 1)
   (t
    (1+ (codex-ide--command-output-count-newlines
         output
         (codex-ide--command-output-trimmed-end output))))))

(defun codex-ide--command-output-start-after-lines (output line-count)
  "Return the index after LINE-COUNT newline-terminated lines in OUTPUT."
  (let ((len (length output))
        (seen 0)
        (pos 0))
    (while (and (< pos len)
                (< seen line-count))
      (when (= (aref output pos) ?\n)
        (setq seen (1+ seen)))
      (setq pos (1+ pos)))
    pos))

(defun codex-ide--command-output-render-range (output)
  "Return the raw OUTPUT range to render into the transcript as (START . END)."
  (let ((start 0)
        (end (length output)))
    (when (integerp codex-ide-renderer-command-output-max-rendered-lines)
      (let* ((line-count (codex-ide--command-output-line-count output))
             (hidden-lines
              (max 0
                   (- line-count
                      (max 0 codex-ide-renderer-command-output-max-rendered-lines)))))
        (setq start
              (max start
                   (codex-ide--command-output-start-after-lines
                    output
                    hidden-lines)))))
    (when (integerp codex-ide-renderer-command-output-max-rendered-chars)
      (setq start
            (max start
                 (- end
                    (max 0 codex-ide-renderer-command-output-max-rendered-chars)))))
    (cons (min start end) end)))

(defun codex-ide--command-output-truncation-notice ()
  "Return the transcript notice inserted after truncated command output."
  "    ... transcript output truncated; showing latest output.\n")

(defun codex-ide--format-command-output-text (output &optional truncated)
  "Return prefixed display text for raw command OUTPUT."
  (when (and (stringp output) (not (string-empty-p output)))
    (let* ((ends-with-newline (string-suffix-p "\n" output))
           (body (if ends-with-newline
                     (substring output 0 -1)
                   output))
           (lines (split-string body "\n")))
      (concat
       (when truncated
         (codex-ide--command-output-truncation-notice))
       (mapconcat (lambda (line) (concat "    " line)) lines "\n")
       (if ends-with-newline "\n" "")))))

(defun codex-ide--command-output-state-full-text (state)
  "Return the full command output text retained in STATE."
  (or (plist-get state :output-text)
      (when-let* ((chunks (plist-get state :output-chunks)))
        (mapconcat #'identity (nreverse (copy-sequence chunks)) ""))))

(defun codex-ide--command-output-state-has-full-text-p (state)
  "Return non-nil when STATE retains any full command output text."
  (let ((text (codex-ide--command-output-state-full-text state)))
    (and (stringp text)
         (not (string-empty-p text)))))

(defun codex-ide--command-output-state-line-count (state)
  "Return the cached full command output display line count in STATE."
  (let ((char-count (or (plist-get state :output-char-count) 0)))
    (cond
     ((= char-count 0) 0)
     ((not (plist-get state :output-seen-non-whitespace)) 1)
     (t
      (1+ (- (or (plist-get state :output-newline-count) 0)
             (or (plist-get state
                            :output-trailing-whitespace-newline-count)
                 0)))))))

(defun codex-ide--command-output-state-update-counters (state delta)
  "Return STATE with command output counters updated for DELTA."
  (let ((index 0)
        (length (length delta))
        (newline-count (or (plist-get state :output-newline-count) 0))
        (trailing-newline-count
         (or (plist-get state :output-trailing-whitespace-newline-count) 0))
        (seen-non-whitespace (plist-get state :output-seen-non-whitespace)))
    (while (< index length)
      (let ((char (aref delta index)))
        (if (memq char '(?\s ?\t ?\n ?\r ?\f ?\v))
            (when (= char ?\n)
              (setq newline-count (1+ newline-count)
                    trailing-newline-count (1+ trailing-newline-count)))
          (setq seen-non-whitespace t
                trailing-newline-count 0)))
      (setq index (1+ index)))
    (setq state (plist-put state :output-newline-count newline-count))
    (setq state
          (plist-put state
                     :output-trailing-whitespace-newline-count
                     trailing-newline-count))
    (plist-put state :output-seen-non-whitespace seen-non-whitespace)))

(defun codex-ide--command-output-trim-tail (text)
  "Return the capped transcript tail for command output TEXT."
  (let* ((range (codex-ide--command-output-render-range text)))
    (substring text (car range) (cdr range))))

(defun codex-ide--command-output-state-append-delta (state delta)
  "Return STATE updated with streamed command output DELTA.
The full output is retained as chunks, while display metadata is maintained
incrementally for transcript rendering."
  (when (plist-get state :output-text)
    (let ((existing-output (plist-get state :output-text)))
      (setq state (plist-put state :output-text nil))
      (setq state (plist-put state :output-chunks nil))
      (setq state (plist-put state :output-char-count nil))
      (setq state (plist-put state :output-newline-count nil))
      (setq state
            (plist-put state :output-trailing-whitespace-newline-count nil))
      (setq state (plist-put state :output-seen-non-whitespace nil))
      (setq state (plist-put state :output-tail-text nil))
      (setq state (plist-put state :output-line-count nil))
      (setq state (plist-put state :output-visible-line-count nil))
      (setq state (plist-put state :output-truncated nil))
      (setq state
            (codex-ide--command-output-state-append-delta
             state
             existing-output))))
  (let* ((tail (concat (or (plist-get state :output-tail-text) "") delta))
         (tail (codex-ide--command-output-trim-tail tail))
         (char-count (+ (or (plist-get state :output-char-count) 0)
                        (length delta))))
    (setq state (plist-put state :output-chunks
                           (cons delta (plist-get state :output-chunks))))
    (setq state (plist-put state :output-char-count char-count))
    (setq state (codex-ide--command-output-state-update-counters state delta))
    (setq state (plist-put state :output-tail-text tail))
    (let* ((line-count (codex-ide--command-output-state-line-count state))
           (visible-line-count (codex-ide--command-output-line-count tail))
           (truncated (or (< (length tail) char-count)
                          (< visible-line-count line-count))))
      (setq state (plist-put state :output-line-count line-count))
      (setq state (plist-put state :output-visible-line-count
                             (if truncated
                                 (min visible-line-count line-count)
                               line-count)))
      (plist-put state :output-truncated truncated))))

(defun codex-ide--json-encode-string-or-nil (value)
  "Return VALUE JSON-encoded when possible, or nil on encoding failure."
  (when value
    (condition-case nil
        (json-encode value)
      (error nil))))

(defun codex-ide--json-object-or-array-string-p (text)
  "Return non-nil when TEXT appears to contain a JSON object or array."
  (and (stringp text)
       (string-match-p "\\`[[:space:]\n\r\t]*[[{]" text)))

(defun codex-ide--prettify-json-string-or-nil (text)
  "Return pretty-printed JSON TEXT, or nil when TEXT is not valid JSON."
  (when (codex-ide--json-object-or-array-string-p text)
    (condition-case nil
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (json-pretty-print-buffer)
          (buffer-string))
      (error nil))))

(defun codex-ide--mcp-result-display-text (text)
  "Return transcript display text for MCP result TEXT."
  (or (codex-ide--prettify-json-string-or-nil text)
      text))

(defun codex-ide--mcp-result-text (item)
  "Return a transcript-ready result string for MCP tool call ITEM."
  (let ((result
         (or (alist-get 'result item)
             (alist-get 'output item)
             (alist-get 'content item)
             (alist-get 'response item))))
    (cond
     ((stringp result) result)
     ((null result) nil)
     ((vectorp result)
      (or (let ((parts nil))
            (mapc
             (lambda (entry)
               (let ((text (alist-get 'text entry)))
                 (when (and (stringp text)
                            (not (string-empty-p text)))
                   (push text parts))))
             result)
            (when parts
              (string-join (nreverse parts) "\n\n")))
          (codex-ide--json-encode-string-or-nil result)))
     ((listp result)
      (or (alist-get 'text result)
          (codex-ide--json-encode-string-or-nil result)))
     (t
      (codex-ide--json-encode-string-or-nil result)))))

(defun codex-ide--item-result-header-prefix-text (overlay)
  "Return the non-action header text for item result OVERLAY."
  (let* ((line-count (overlay-get overlay :line-count))
         (visible-line-count (overlay-get overlay :visible-line-count))
         (truncated (overlay-get overlay :truncated))
         (line-label (if (= line-count 1) "line" "lines"))
         (complete (overlay-get overlay :complete))
         (label (or (overlay-get overlay :label) "output")))
    (format "  └ %s: %d %s%s%s "
            label
            line-count
            line-label
            (if truncated
                (format ", showing last %d" visible-line-count)
              "")
            (if complete "" ", streaming"))))

(defun codex-ide--item-result-open-function (overlay)
  "Return the open function for item result OVERLAY."
  (or (overlay-get overlay :open-function)
      #'codex-ide--open-item-result-overlay))

(defun codex-ide--mark-compact-detail-region (start end)
  "Mark transcript text between START and END as compact-hideable detail."
  (when (< start end)
    (add-text-properties
     start
     end
     (codex-ide--item-detail-text-properties))))

(defun codex-ide--local-transcript-overlay-end (overlay)
  "Return the local insertion continuation point for item-result OVERLAY."
  (when (and (codex-ide--local-transcript-insertion-p)
             (overlayp overlay)
             (overlay-buffer overlay))
    (let ((end-marker (or (overlay-get overlay :body-end)
                          (overlay-get overlay :header-end))))
      (when (and (markerp end-marker)
                 (marker-buffer end-marker))
        (marker-position end-marker)))))

(defun codex-ide--restore-local-transcript-point-after-overlay (overlay)
  "Move point after OVERLAY when parent-owned insertion is active."
  (when-let* ((end (codex-ide--local-transcript-overlay-end overlay)))
    (goto-char end)
    (codex-ide--transcript-render-context-note-point)))

(defmacro codex-ide--with-item-result-transcript-mutation
    (overlay restore-point moving &rest body)
  "Run BODY while enforcing item-result transcript insertion rules.

When parent-owned local insertion is active, leave point at OVERLAY's
continuation point after BODY.  Otherwise restore RESTORE-POINT or move to
`point-max' when MOVING is non-nil."
  (declare (indent 3) (debug (form form form body)))
  `(let ((local-context (codex-ide--local-transcript-render-context))
         (local-insertion (codex-ide--local-transcript-insertion-p)))
     ,@body
     (cond
      (local-context
       (codex-ide--restore-local-transcript-point-after-overlay ,overlay)
       (codex-ide--transcript-render-context-note-point local-context))
      (local-insertion
       (codex-ide--restore-local-transcript-point-after-overlay ,overlay))
      (,restore-point
       (codex-ide--restore-input-point-marker ,restore-point))
      (,moving
       (goto-char (point-max))))))

(defun codex-ide--item-result-state-full-text (state item-type)
  "Return full result text retained in STATE for ITEM-TYPE."
  (or (plist-get state :result-full-text)
      (and (equal item-type "commandExecution")
           (codex-ide--command-output-state-full-text state))))

(defun codex-ide--item-result-overlay-full-text (overlay)
  "Return full result text retained by OVERLAY."
  (or (overlay-get overlay :result-full-text)
      ;; Defensive fallback for live buffers created before the full-text
      ;; model was unified. This can be truncated/decorated transcript text.
      (overlay-get overlay :display-text)))

(defun codex-ide--item-result-text (overlay)
  "Return the full result text for item result OVERLAY."
  (let* ((session (overlay-get overlay :session))
         (item-id (overlay-get overlay :item-id))
         (item-type (overlay-get overlay :item-type))
         (state (and session item-id
                     (codex-ide--item-state session item-id))))
    (or (codex-ide--item-result-state-full-text state item-type)
        (codex-ide--item-result-overlay-full-text overlay)
        "")))

(defun codex-ide--item-result-display-source-text (overlay full-text)
  "Return the source text used for OVERLAY's inline display body."
  (pcase (overlay-get overlay :item-type)
    ("mcpToolCall"
     (codex-ide--mcp-result-display-text full-text))
    (_ full-text)))

(defun codex-ide--materialize-item-result-display-text (overlay)
  "Compute and cache OVERLAY's inline display text on demand."
  (let* ((full-text (or (codex-ide--item-result-text overlay) ""))
         (display-output-text
          (codex-ide--item-result-display-source-text overlay full-text))
         (visible-range
          (codex-ide--command-output-render-range display-output-text))
         (visible-output
          (substring display-output-text
                     (car visible-range)
                     (cdr visible-range)))
         (truncated (> (car visible-range) 0))
         (display-text
          (or (codex-ide--format-command-output-text visible-output truncated)
              (and truncated
                   (codex-ide--command-output-truncation-notice))
              "")))
    (overlay-put overlay :display-text display-text)
    (overlay-put overlay :result-full-text full-text)
    (overlay-put overlay :lazy-display-text nil)
    (overlay-put overlay :line-count
                 (codex-ide--command-output-line-count display-output-text))
    (overlay-put overlay :visible-line-count
                 (codex-ide--command-output-line-count visible-output))
    (overlay-put overlay :truncated truncated)
    (overlay-put overlay :body-properties
                 (or (overlay-get overlay :body-properties)
                     (codex-ide--current-agent-text-properties)))
    (when-let* ((session (overlay-get overlay :session))
                (item-id (overlay-get overlay :item-id))
                (state (codex-ide--item-state session item-id)))
      (setq state (plist-put state :result-full-text full-text))
      (setq state (plist-put state :result-display-text display-output-text))
      (codex-ide--put-item-state session item-id state))
    display-text))

(defun codex-ide--item-result-display-text (overlay)
  "Return OVERLAY's inline display text, materializing lazy text if needed."
  (let ((display-text (overlay-get overlay :display-text)))
    (cond
     ((and (overlay-get overlay :lazy-display-text)
           (not (stringp display-text)))
      (codex-ide--materialize-item-result-display-text overlay))
     ((stringp display-text) display-text)
     (t ""))))

(defun codex-ide--item-result-buffer-name (overlay)
  "Return the buffer name for full item result OVERLAY."
  (let* ((session (overlay-get overlay :session))
         (item-id (overlay-get overlay :item-id))
         (item-type (overlay-get overlay :item-type))
         (directory (and session (codex-ide-session-directory session)))
         (project (and directory
                       (file-name-nondirectory
                        (directory-file-name directory)))))
    (format (if (equal item-type "commandExecution")
                "*codex-output[%s:%s]*"
              "*codex-item-result[%s:%s]*")
            (or project "session")
            (or item-id "item"))))

(defun codex-ide--item-result-header-text (overlay)
  "Return the optional header text for full item result OVERLAY."
  (let* ((session (overlay-get overlay :session))
         (item-id (overlay-get overlay :item-id))
         (state (and session item-id
                     (codex-ide--item-state session item-id)))
         (item (plist-get state :item))
         (item-type (and (listp item) (alist-get 'type item))))
    (pcase item-type
      ("commandExecution"
       (when-let* ((command (alist-get 'command item)))
         (concat "$ " (codex-ide--display-command-string command))))
      ("mcpToolCall"
       (format "%s/%s"
               (or (alist-get 'server item) "mcp")
               (or (alist-get 'tool item) "tool")))
      (_ nil))))

(defun codex-ide--open-item-result-overlay (overlay)
  "Open full item result for OVERLAY in a separate buffer."
  (unless (overlayp overlay)
    (user-error "No item result at point"))
  (let* ((output (codex-ide--item-result-text overlay))
         (header (codex-ide--item-result-header-text overlay))
         (buffer (get-buffer-create
                  (codex-ide--item-result-buffer-name overlay))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when header
          (insert header "\n\n"))
        (insert output)
        (unless (or (string-empty-p output)
                    (string-suffix-p "\n" output))
          (insert "\n"))
        (goto-char (point-min))
        (special-mode)
        (setq-local buffer-undo-list t)
        (when (bound-and-true-p visual-line-mode)
          (visual-line-mode -1))
        (when (bound-and-true-p font-lock-mode)
          (font-lock-mode -1))))
    (pop-to-buffer buffer)))

(defun codex-ide--toggle-item-result-overlay (overlay)
  "Toggle item result OVERLAY.
Return non-nil when OVERLAY was toggled."
  (when (and (overlayp overlay)
             (buffer-live-p (overlay-buffer overlay)))
    (let ((folded (not (overlay-get overlay :folded)))
          (codex-ide--preserve-transcript-window-follow-anchor nil))
      (overlay-put overlay :folded folded)
      (overlay-put overlay 'invisible (and folded t))
      (let ((display-text
             (if folded
                 (or (overlay-get overlay :display-text) "")
               (codex-ide--item-result-display-text overlay))))
        (codex-ide--set-item-result-header overlay)
        (codex-ide--set-item-result-body overlay display-text))
      t)))

(defun codex-ide-open-item-result-at-point (&optional pos)
  "Open full item result for the result block at POS.
Return non-nil when an item result block was found."
  (interactive)
  (if-let* ((overlay (codex-ide--item-result-overlay-at-point pos)))
      (progn
        (funcall (codex-ide--item-result-open-function overlay) overlay)
        t)
    (user-error "No item result at point")))

(defun codex-ide--set-item-result-header (overlay)
  "Refresh the visible header for item result OVERLAY."
  (let ((buffer (overlay-buffer overlay))
        (header-start (overlay-get overlay :header-start))
        (header-end (overlay-get overlay :header-end))
        (body-start (overlay-get overlay :body-start))
        (body-end (overlay-get overlay :body-end)))
    (when (and (buffer-live-p buffer)
               (markerp header-start)
               (markerp header-end)
               (markerp body-start)
               (markerp body-end))
      (with-current-buffer buffer
        (let ((session (codex-ide--session-for-buffer buffer))
              (start (marker-position header-start)))
          (codex-ide--with-transcript-render-transaction-at
           (session buffer start :local (codex-ide--local-transcript-insertion-p))
           (codex-ide--maybe-save-transcript-position
            start
            (codex-ide--without-undo-recording
             (let ((inhibit-read-only t)
                   (restore-point (codex-ide--input-point-marker session))
                   (moving (= (point) (point-max)))
                   (body-empty (= (marker-position body-start)
                                  (marker-position body-end)))
                   (header-prefix-function
                    (or (overlay-get overlay :header-prefix-function)
                        #'codex-ide--item-result-header-prefix-text))
                   (open-function (codex-ide--item-result-open-function overlay))
                   (command-output-p
                    (equal (overlay-get overlay :item-type) "commandExecution")))
               (codex-ide--with-item-result-transcript-mutation
                overlay restore-point moving
                (goto-char start)
                (delete-region start (marker-position header-end))
                (if command-output-p
                    (codex-ide-renderer-insert-command-output-header
                     overlay
                     (funcall header-prefix-function overlay)
                     #'codex-ide--toggle-item-result-overlay
                     open-function
                     :keymap codex-ide-item-result-map
                     :overlay-property codex-ide-item-result-overlay-property)
                  (codex-ide-renderer-insert-item-result-header
                   overlay
                   (funcall header-prefix-function overlay)
                   #'codex-ide--toggle-item-result-overlay
                   open-function
                   :keymap codex-ide-item-result-map
                   :overlay-property codex-ide-item-result-overlay-property
                   :toggle-help-echo (overlay-get overlay :toggle-help-echo)
                   :toggle-button-help (overlay-get overlay :toggle-button-help)
                   :open-button-label (overlay-get overlay :open-button-label)
                   :open-button-help (overlay-get overlay :open-button-help)
                   :open-button-keymap (codex-ide-nav-button-keymap)))
                (codex-ide--mark-compact-detail-region start (point))
                (set-marker header-start start)
                (set-marker header-end (point))
                (set-marker body-start (point))
                (when body-empty
                  (set-marker body-end (point)))
                (move-overlay overlay
                              (marker-position body-start)
                              (marker-position body-end))
                (codex-ide--advance-active-boundary-after buffer body-end)
                (codex-ide--freeze-region (marker-position header-start)
                                          (marker-position header-end))))))))))))

(defun codex-ide--set-item-result-body (overlay display-text)
  "Refresh OVERLAY's visible body using DISPLAY-TEXT.
When OVERLAY is folded, remove the body text from the transcript buffer."
  (let ((buffer (overlay-buffer overlay))
        (body-start (overlay-get overlay :body-start))
        (body-end (overlay-get overlay :body-end)))
    (when (and (buffer-live-p buffer)
               (markerp body-start)
               (markerp body-end))
      (with-current-buffer buffer
        (let ((codex-ide--current-agent-item-type
               (or (overlay-get overlay :item-type)
                   "commandExecution")))
          (let ((session (codex-ide--session-for-buffer buffer))
                (transaction-position (marker-position body-start)))
            (codex-ide--with-transcript-render-transaction-at
             (session buffer transaction-position
                      :local (codex-ide--local-transcript-insertion-p))
             (codex-ide--maybe-save-transcript-position
              transaction-position
              (codex-ide--without-undo-recording
               (let ((inhibit-read-only t)
                     (restore-point (codex-ide--input-point-marker session))
                     (moving (= (point) (point-max)))
                     (body-insert-function
                      (or (overlay-get overlay :body-insert-function)
                          #'codex-ide-renderer-insert-item-result-body))
                     start)
                 (codex-ide--with-item-result-transcript-mutation
                  overlay restore-point moving
                  (codex-ide-renderer-clear-result-rail-overlays
                   overlay)
                  (delete-region (marker-position body-start)
                                 (marker-position body-end))
                  (goto-char (marker-position body-start))
                  (setq start (point))
                  (unless (overlay-get overlay :folded)
                    (funcall body-insert-function
                             display-text
                             :keymap codex-ide-item-result-map
                             :overlay overlay
                             :overlay-property codex-ide-item-result-overlay-property
                             :properties (overlay-get overlay :body-properties))
                    (codex-ide--freeze-region start (point)))
                  (set-marker body-end (point))
                  (move-overlay overlay
                                (marker-position body-start)
                                (marker-position body-end))
                  (codex-ide--advance-active-boundary-after buffer body-end))))))))))))

(defun codex-ide--ensure-item-result-block (session item-id)
  "Return the item result overlay for ITEM-ID in SESSION, creating it."
  (let* ((state (codex-ide--item-state session item-id))
         (existing (or (plist-get state :item-result-overlay)
                       (plist-get state :command-output-overlay))))
    (if (and (overlayp existing) (buffer-live-p (overlay-buffer existing)))
        (progn
          (with-current-buffer (overlay-buffer existing)
            (codex-ide--with-item-result-transcript-mutation
             existing nil nil))
          existing)
      (let ((buffer (codex-ide-session-buffer session))
            overlay)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((codex-ide--current-agent-item-type
                   (or (plist-get state :type) "commandExecution")))
              (codex-ide--without-undo-recording
               (let* ((inhibit-read-only t)
                      (restore-point (codex-ide--input-point-marker session))
                      (moving (and (= (point) (point-max)) (not restore-point)))
                      (anchor (or (plist-get state :item-result-anchor-marker)
                                  (plist-get state :command-output-anchor-marker)
                                  (plist-get state :item-detail-marker)))
                      (detail-marker (plist-get state :item-detail-marker))
                      (local-context
                       (codex-ide--local-transcript-render-context))
                      (local-insertion
                       (or local-context
                           (codex-ide--local-transcript-insertion-p)))
                      (active-boundary (codex-ide--active-input-boundary-marker buffer))
                      (insertion-position
                       (if (and (markerp anchor)
                                (eq (marker-buffer anchor) buffer))
                           (marker-position anchor)
                         (if local-insertion
                             (point)
                           (codex-ide--transcript-insertion-position buffer))))
                      (advance-active-boundary
                       (and (not local-insertion)
                            active-boundary
                            (= insertion-position (marker-position active-boundary))))
                      (initial-folded
                       (if (plist-member state :item-result-initial-folded)
                           (plist-get state :item-result-initial-folded)
                         codex-ide-renderer-command-output-fold-on-start))
                      header-start
                      header-end
                      body-start
                      body-end
                      (command-output-p (equal (plist-get state :type)
                                               "commandExecution")))
                 (codex-ide--with-transcript-render-transaction-at
                  (session buffer insertion-position :local local-insertion)
                  (codex-ide--maybe-save-transcript-position insertion-position
							     (goto-char insertion-position)
							     (setq header-start (copy-marker (point)))
							     (setq overlay (make-overlay (point) (point) buffer nil nil))
							     (overlay-put overlay 'face 'codex-ide-command-output-face)
							     (overlay-put overlay codex-ide-item-result-overlay-property overlay)
							     (overlay-put overlay :session session)
							     (overlay-put overlay :item-id item-id)
							     (overlay-put overlay :item-type (plist-get state :type))
							     (overlay-put overlay :label (or (plist-get state :item-result-label)
											     "output"))
							     (overlay-put overlay :header-prefix-function
									  (plist-get state :item-result-header-prefix-function))
							     (overlay-put overlay :body-insert-function
									  (plist-get state :item-result-body-insert-function))
							     (overlay-put overlay :open-function
									  (plist-get state :item-result-open-function))
							     (overlay-put overlay :open-button-label
									  (plist-get state :item-result-open-button-label))
							     (overlay-put overlay :open-button-help
									  (plist-get state :item-result-open-button-help))
							     (overlay-put overlay :toggle-help-echo
									  (plist-get state :item-result-toggle-help-echo))
							     (overlay-put overlay :toggle-button-help
									  (plist-get state :item-result-toggle-button-help))
							     (overlay-put overlay :buffer-name
									  (plist-get state :item-result-buffer-name))
							     (overlay-put overlay :directory
									  (plist-get state :item-result-directory))
							     (overlay-put overlay :diff-stats
									  (plist-get state :item-result-stats))
							     (overlay-put overlay :header-start header-start)
							     (overlay-put overlay :display-text "")
							     (overlay-put overlay :line-count 0)
							     (overlay-put overlay :visible-line-count 0)
							     (overlay-put overlay :truncated nil)
							     (overlay-put overlay :folded initial-folded)
							     (overlay-put overlay :complete nil)
							     (overlay-put overlay 'invisible (and initial-folded t))
							     (overlay-put overlay :body-properties nil)
							     (if command-output-p
								 (codex-ide-renderer-insert-command-output-header
								  overlay
								  (funcall
								   (or (overlay-get overlay :header-prefix-function)
								       #'codex-ide--item-result-header-prefix-text)
								   overlay)
								  #'codex-ide--toggle-item-result-overlay
								  (codex-ide--item-result-open-function overlay)
								  :keymap codex-ide-item-result-map
								  :overlay-property codex-ide-item-result-overlay-property)
							       (codex-ide-renderer-insert-item-result-header
								overlay
								(funcall
								 (or (overlay-get overlay :header-prefix-function)
								     #'codex-ide--item-result-header-prefix-text)
								 overlay)
								#'codex-ide--toggle-item-result-overlay
								(codex-ide--item-result-open-function overlay)
								:keymap codex-ide-item-result-map
								:overlay-property codex-ide-item-result-overlay-property
								:toggle-help-echo (overlay-get overlay :toggle-help-echo)
								:toggle-button-help (overlay-get overlay :toggle-button-help)
								:open-button-label (overlay-get overlay :open-button-label)
								:open-button-help (overlay-get overlay :open-button-help)))
							     (codex-ide--mark-compact-detail-region
							      (marker-position header-start)
							      (point))
							     (setq header-end (copy-marker (point)))
							     (setq body-start (copy-marker (point)))
							     (setq body-end (copy-marker (point)))
							     (overlay-put overlay :header-end header-end)
							     (overlay-put overlay :body-start body-start)
							     (overlay-put overlay :body-end body-end)
							     (codex-ide--freeze-region (marker-position header-start)
										       (marker-position header-end))
							     (codex-ide--advance-append-boundary-after
							      buffer
							      insertion-position
							      (point))
							     (when advance-active-boundary
							       (set-marker active-boundary (point)))
							     (when (and (markerp anchor)
									(not (eq anchor detail-marker)))
							       (set-marker anchor nil))
							     (codex-ide--with-item-result-transcript-mutation
							      overlay restore-point moving)))))))
          (setq state (plist-put state :item-result-overlay overlay))
          (setq state (plist-put state :item-result-anchor-marker nil))
          (when (equal (plist-get state :type) "commandExecution")
            (setq state (plist-put state :command-output-overlay overlay))
            (setq state (plist-put state :command-output-anchor-marker nil)))
          (codex-ide--put-item-state session item-id state)
          overlay)))))

(defun codex-ide--append-item-result-text (session item-id text)
  "Append item result TEXT for ITEM-ID in SESSION."
  (when (and (stringp text) (not (string-empty-p text)))
    (when-let* ((overlay (codex-ide--ensure-item-result-block session item-id)))
      (let* ((state (codex-ide--item-state session item-id))
             (state-output-text
              (codex-ide--item-result-state-full-text
               state
               (plist-get state :type)))
             (state-display-text
              (plist-get state :result-display-text))
             (previous (or (codex-ide--item-result-overlay-full-text overlay)
                           ""))
             output-text
             display-output-text
             visible-range
             visible-output
             display-text
             truncated)
        (setq output-text (or state-output-text (concat previous text))
              display-output-text (or state-display-text output-text)
              visible-range
              (codex-ide--command-output-render-range display-output-text)
              visible-output
              (substring display-output-text
                         (car visible-range)
                         (cdr visible-range))
              truncated (> (car visible-range) 0)
              display-text
              (or (codex-ide--format-command-output-text
                   visible-output
                   truncated)
                  (and truncated
                       (codex-ide--command-output-truncation-notice))
                  ""))
        (setq state (plist-put state :result-full-text output-text))
        (setq state (plist-put state :result-display-text display-output-text))
        (codex-ide--put-item-state session item-id state)
        (overlay-put overlay :result-full-text output-text)
        (let* ((line-count
                (codex-ide--command-output-line-count display-output-text))
               (visible-line-count
                (codex-ide--command-output-line-count visible-output)))
          (overlay-put overlay :line-count line-count)
          (overlay-put overlay :visible-line-count
                       (if truncated
                           (min visible-line-count line-count)
                         line-count))
          (overlay-put overlay :truncated truncated))
        (when (not (equal display-text
                          (overlay-get overlay :display-text)))
          (overlay-put overlay :display-text display-text)
          (overlay-put overlay
                       :body-properties
                       (codex-ide--current-agent-text-properties)))
        (codex-ide--set-item-result-header overlay)
        (codex-ide--set-item-result-body
         overlay
         (or (overlay-get overlay :display-text) ""))
        (codex-ide--ensure-active-input-prompt-spacing session)))))

(defun codex-ide--render-command-output-state (session item-id)
  "Render command output state for ITEM-ID in SESSION."
  (when-let* ((overlay (codex-ide--ensure-item-result-block session item-id)))
    (let* ((state (codex-ide--item-state session item-id))
           (tail (or (plist-get state :output-tail-text)
                     (let* ((full-text
                             (or (codex-ide--command-output-state-full-text state)
                                 ""))
                            (visible-range
                             (codex-ide--command-output-render-range full-text)))
                       (substring full-text
                                  (car visible-range)
                                  (cdr visible-range)))))
           (line-count (or (plist-get state :output-line-count)
                           (codex-ide--command-output-line-count
                            (or (codex-ide--command-output-state-full-text state)
                                ""))))
           (visible-line-count
            (or (plist-get state :output-visible-line-count)
                (codex-ide--command-output-line-count tail)))
           (truncated
            (if (plist-member state :output-truncated)
                (plist-get state :output-truncated)
              (< visible-line-count line-count)))
           (display-text
            (or (codex-ide--format-command-output-text tail truncated)
                (and truncated
                     (codex-ide--command-output-truncation-notice))
                "")))
      (overlay-put overlay :line-count line-count)
      (overlay-put overlay :visible-line-count
                   (if truncated
                       (min visible-line-count line-count)
                     line-count))
      (overlay-put overlay :truncated truncated)
      (when (not (equal display-text
                        (overlay-get overlay :display-text)))
        (overlay-put overlay :display-text display-text)
        (overlay-put overlay
                     :body-properties
                     (codex-ide--current-agent-text-properties)))
      (codex-ide--set-item-result-header overlay)
      (codex-ide--set-item-result-body
       overlay
       (or (overlay-get overlay :display-text) ""))
      (codex-ide--ensure-active-input-prompt-spacing session))))

(defun codex-ide--persist-result-overlay-state
    (session item-id &optional full-text)
  "Persist durable result text for ITEM-ID from SESSION onto its overlay.
Per-item state is cleared after completion; overlays remain interactive, so the
full text needed by open buttons must live on the overlay as
`:result-full-text'."
  (when-let* ((state (codex-ide--item-state session item-id))
              (overlay (or (plist-get state :item-result-overlay)
                           (plist-get state :command-output-overlay))))
    (when-let* ((text (or full-text
                          (codex-ide--item-result-state-full-text
                           state
                           (plist-get state :type)))))
      (overlay-put overlay :result-full-text text))
    overlay))

(defun codex-ide--store-command-output-delta (session item-id delta)
  "Store streamed command output DELTA for ITEM-ID in SESSION."
  (let* ((state (or (codex-ide--item-state session item-id) '()))
         (state (codex-ide--command-output-state-append-delta state delta)))
    (codex-ide--put-item-state session item-id state)
    state))

(defun codex-ide--complete-item-result-block (session item-id output)
  "Ensure item result for ITEM-ID is rendered and folded after completion."
  (let* ((state (codex-ide--item-state session item-id))
         (overlay (or (plist-get state :item-result-overlay)
                      (plist-get state :command-output-overlay))))
    (when (and (stringp output)
               (not (string-empty-p output))
               (not (and (overlayp overlay)
                         (buffer-live-p (overlay-buffer overlay)))))
      (codex-ide--append-item-result-text session item-id output)
      (setq state (codex-ide--item-state session item-id)
            overlay (or (plist-get state :item-result-overlay)
                        (plist-get state :command-output-overlay))))
    (codex-ide--persist-result-overlay-state session item-id output)
    (when (and (overlayp overlay)
               (buffer-live-p (overlay-buffer overlay)))
      (overlay-put overlay :complete t)
      (overlay-put overlay :folded t)
      (overlay-put overlay 'invisible t)
      (codex-ide--set-item-result-header overlay)
      (codex-ide--set-item-result-body
       overlay
       (or (overlay-get overlay :display-text) "")))))

(defun codex-ide--complete-command-output-block (session item-id output)
  "Ensure command output for ITEM-ID is rendered and folded after completion."
  (when (and (stringp output)
             (not (string-empty-p output))
             (not (codex-ide--command-output-state-has-full-text-p
                   (codex-ide--item-state session item-id))))
    (codex-ide--store-command-output-delta session item-id output)
    (codex-ide--render-command-output-state session item-id))
  (when-let* ((state (codex-ide--item-state session item-id)))
    (codex-ide--persist-result-overlay-state
     session
     item-id
     (or (codex-ide--command-output-state-full-text state) output)))
  (codex-ide--complete-item-result-block session item-id output))

(defun codex-ide--complete-restored-item-result-block-lazily
    (session item-id output)
  "Restore ITEM-ID's completed result without rendering OUTPUT inline."
  (when (and (stringp output)
             (not (string-empty-p output)))
    (let* ((state (copy-tree (or (codex-ide--item-state session item-id) '())))
           (line-count (codex-ide--command-output-line-count output)))
      (setq state (plist-put state :result-full-text output))
      (setq state (plist-put state :result-display-text nil))
      (setq state (plist-put state :item-result-initial-folded t))
      (codex-ide--put-item-state session item-id state)
      (when-let* ((overlay (codex-ide--ensure-item-result-block session item-id)))
        (overlay-put overlay :result-full-text output)
        (overlay-put overlay :display-text nil)
        (overlay-put overlay :lazy-display-text t)
        (overlay-put overlay :line-count line-count)
        (overlay-put overlay :visible-line-count line-count)
        (overlay-put overlay :truncated nil)
        (overlay-put overlay :complete t)
        (overlay-put overlay :folded t)
        (overlay-put overlay 'invisible t)
        (overlay-put overlay :body-properties
                     (codex-ide--current-agent-text-properties))
        (codex-ide--set-item-result-header overlay)
        (codex-ide--set-item-result-body overlay "")
        (codex-ide--ensure-active-input-prompt-spacing session)
        overlay))))

(defun codex-ide--item-result-overlay-at-point (&optional pos)
  "Return the item result overlay at POS, or nil."
  (let* ((pos (or pos (point)))
         (overlay (get-char-property pos codex-ide-item-result-overlay-property)))
    (cond
     ((overlayp overlay) overlay)
     ((and (> pos (point-min))
           (overlayp (get-char-property
                      (1- pos)
                      codex-ide-item-result-overlay-property)))
      (get-char-property (1- pos) codex-ide-item-result-overlay-property))
     (t nil))))

(defun codex-ide-toggle-item-result-at-point (&optional pos)
  "Toggle an item result block at POS.
Return non-nil when an item result block was found."
  (interactive)
  (when-let* ((overlay (codex-ide--item-result-overlay-at-point pos)))
    (codex-ide--toggle-item-result-overlay overlay)))

(defconst codex-ide--command-analysis-max-length 4096
  "Maximum displayed command length for semantic summaries.")

(defun codex-ide--command-analysis (command)
  "Return the display text and semantic summaries for COMMAND."
  (let* ((outer (if (stringp command)
                    (codex-ide--split-shell-words command t)
                  (codex-ide--command-argv command)))
         (inner (codex-ide--shell-wrapper-inner-command outer))
         (display-command (or inner (codex-ide--shell-command-string command)))
         (summarize (<= (length display-command)
                        codex-ide--command-analysis-max-length))
         (words (cond
                 ((not inner)
                  (when (or summarize (codex-ide--rg-executable-p (car outer)))
                    outer))
                 ((or summarize
                      ;; Only oversized searches need their arguments at
                      ;; completion, so check the executable first.
                      (codex-ide--rg-executable-p
                       (car (codex-ide--split-shell-words inner nil t))))
                  (or (codex-ide--split-shell-words inner t) outer))))
         (argv (if (memq 'pipe words)
                   (mapcar (lambda (word) (if (eq word 'pipe) "|" word)) words)
                 words))
         (read-summary (when summarize
                         (codex-ide--command-read-summary argv words)))
         (search-request (codex-ide--rg-search-request argv)))
    (list :display-command display-command
          :read-summary read-summary
          :search-request search-request
          :search-summary (when (and summarize search-request)
                            (codex-ide--search-summary
                             (car search-request) (cadr search-request))))))

(defconst codex-ide--command-summary-preview-max-width 96
  "Maximum display width for generic command summary previews.")

(defun codex-ide--truncate-display-string (text max-width)
  "Return TEXT truncated to MAX-WIDTH display columns with ellipsis."
  (if (<= (string-width text) max-width)
      text
    (let ((ellipsis "...")
          (pos 0)
          (width 0)
          (limit (max 0 (- max-width 3))))
      (while (and (< pos (length text))
                  (<= (+ width (char-width (aref text pos))) limit))
        (setq width (+ width (char-width (aref text pos)))
              pos (1+ pos)))
      (concat (substring text 0 pos) ellipsis))))

(defun codex-ide--command-summary-preview (display-command)
  "Return a single-line preview of DISPLAY-COMMAND."
  (let* ((clipped (> (length display-command)
                     codex-ide--command-analysis-max-length))
         (prefix (if clipped
                     (substring display-command 0 codex-ide--command-analysis-max-length)
                   display-command))
         (single-line
          (replace-regexp-in-string
           "[\r\n]+"
           "↵"
           (string-trim prefix))))
    (when clipped
      (setq single-line (concat single-line "...")))
    (if (string-empty-p single-line)
        "command"
      (codex-ide--truncate-display-string
       single-line
       codex-ide--command-summary-preview-max-width))))

(defun codex-ide--item-detail-line (text)
  "Format TEXT as an indented detail line."
  (format "  └ %s\n" text))

(defun codex-ide--web-search-action-value (key &rest items)
  "Return the first non-nil web search action KEY found in ITEMS."
  (seq-some
   (lambda (item)
     (when-let* ((action (and (listp item) (alist-get 'action item))))
       (alist-get key action)))
   items))

(defun codex-ide--web-search-queries (&rest items)
  "Return a de-duplicated list of non-empty web search queries from ITEMS."
  (cl-remove-duplicates
   (delq nil
         (apply
          #'append
          (mapcar
           (lambda (item)
             (when (listp item)
               (let ((action (alist-get 'action item)))
                 (append (and (stringp (alist-get 'query action))
                              (not (string-empty-p (alist-get 'query action)))
                              (list (alist-get 'query action)))
                         (seq-filter
                          (lambda (query)
                            (and (stringp query)
                                 (not (string-empty-p query))))
                          (alist-get 'queries action))
                         (and (stringp (alist-get 'query item))
                              (not (string-empty-p (alist-get 'query item)))
                              (list (alist-get 'query item)))))))
           items)))
   :test #'equal))

(defun codex-ide--web-search-detail-lines
    (item &optional fallback-item force-query-lines)
  "Return detail lines for web search ITEM.
FALLBACK-ITEM provides fields missing from ITEM.  When FORCE-QUERY-LINES is
non-nil, include query detail lines even when only a single query is present."
  (let* ((action-type (or (codex-ide--web-search-action-value 'type item)
                          (codex-ide--web-search-action-value 'type fallback-item)))
         (pattern (or (codex-ide--web-search-action-value 'pattern item)
                      (codex-ide--web-search-action-value 'pattern fallback-item)))
         (queries (codex-ide--web-search-queries item fallback-item)))
    (cond
     ((and (equal action-type "findInPage") pattern)
      (list (format "pattern: %s" pattern)))
     ((and queries
           (or force-query-lines
               (> (length queries) 1)))
      queries))))

(defun codex-ide--render-web-search-details
    (session item &optional fallback-item force-query-lines insertion-marker skip-lines)
  "Render transcript detail lines for web search ITEM in SESSION.
FALLBACK-ITEM provides fields missing from ITEM.  When FORCE-QUERY-LINES is
non-nil, render query detail lines even when only a single query is present.
When INSERTION-MARKER is non-nil, insert details there instead of appending.
SKIP-LINES is a list of already rendered detail line strings.
Return the rendered detail line strings."
  (let* ((buffer (codex-ide-session-buffer session))
         (lines (seq-remove
                 (lambda (line)
                   (member line skip-lines))
                 (codex-ide--web-search-detail-lines
                  item fallback-item force-query-lines))))
    (when lines
      (let ((text (mapconcat #'codex-ide--item-detail-line lines "")))
        (if (and (markerp insertion-marker)
                 (eq (marker-buffer insertion-marker) buffer))
            (codex-ide--insert-item-detail-text-at-marker
             buffer
             insertion-marker
             text)
          (codex-ide--append-item-detail-text buffer text))))
    lines))

(defun codex-ide--append-shell-command-detail (buffer command)
  "Append COMMAND as an indented, shell-highlighted detail line to BUFFER."
  (when (and (stringp command)
             (not (string-empty-p command))
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (codex-ide--without-undo-recording
       (let* ((inhibit-read-only t)
              (session (codex-ide--session-for-buffer buffer))
              (moving (= (point) (point-max)))
              (original-point (copy-marker (point) t))
              (active-boundary (codex-ide--active-input-boundary-marker buffer))
              (target-marker (codex-ide--item-detail-target-marker buffer))
              (insertion-position
               (if target-marker
                   (marker-position target-marker)
                 (codex-ide--transcript-insertion-position buffer)))
              (advance-active-boundary
               (and active-boundary
                    (= insertion-position (marker-position active-boundary))))
              end)
         (codex-ide--with-transcript-render-transaction-at
          (session buffer insertion-position)
          (codex-ide--maybe-save-transcript-position
           insertion-position
           (goto-char insertion-position)
           (setq end
                 (cdr
                  (codex-ide-renderer-insert-shell-command-detail
                   command
                   (append (codex-ide--item-detail-text-properties)
                           (codex-ide--current-agent-text-properties)))))
           (when target-marker
             (set-marker target-marker end))
           (codex-ide--finish-transcript-append
            buffer
            insertion-position
            end
            active-boundary
            advance-active-boundary)
           (if moving
               (goto-char (point-max))
             (goto-char original-point))
           (set-marker original-point nil))))))))

(defun codex-ide--file-change-diff-face (line)
  "Return the face to use for file-change diff LINE."
  (cond
   ((string-prefix-p "@@" line) 'codex-ide-file-diff-hunk-face)
   ((or (string-prefix-p "diff --git" line)
        (string-prefix-p "--- " line)
        (string-prefix-p "+++ " line)
        (string-prefix-p "index " line))
    'codex-ide-file-diff-header-face)
   ((string-prefix-p "+" line) 'codex-ide-file-diff-added-face)
   ((string-prefix-p "-" line) 'codex-ide-file-diff-removed-face)
   (t 'codex-ide-file-diff-context-face)))

(defun codex-ide--diff-line-count (text)
  "Return the raw line count for TEXT."
  (if (string-empty-p text)
      0
    (length (split-string text "\n"))))

(defun codex-ide--file-change-diff-stats (diff-text)
  "Return a plist summarizing DIFF-TEXT."
  (let ((added 0)
        (removed 0)
        filename)
    (dolist (line (split-string diff-text "\n"))
      (cond
       ((and (not filename)
             (string-match
              (rx line-start "diff --git " (? "a/")
                  (group (+ (not (any " \n")))))
              line))
        (setq filename (match-string 1 line)))
       ((string-match (rx line-start "+++" (+ space) (? "b/")
                          (group (+ (not (any " \n")))))
                      line)
        (setq filename (or filename (match-string 1 line))))
       ((and (string-prefix-p "+" line)
             (not (string-prefix-p "+++" line)))
        (setq added (1+ added)))
       ((and (string-prefix-p "-" line)
             (not (string-prefix-p "---" line)))
        (setq removed (1+ removed)))))
    (list :filename (or filename "changes")
          :added added
          :removed removed
          :line-count (codex-ide--diff-line-count diff-text))))

(defun codex-ide--file-change-diff-header-prefix-text (overlay)
  "Return summary header text for file-change diff OVERLAY."
  (let* ((stats (or (overlay-get overlay :diff-stats) '()))
         (filename (or (plist-get stats :filename) "changes"))
         (added (or (plist-get stats :added) 0))
         (removed (or (plist-get stats :removed) 0))
         (line-count (or (plist-get stats :line-count) 0))
         (line-label (if (= line-count 1) "line" "lines")))
    (format "  └ diff: %s (+%d/-%d, %d %s) "
            filename added removed line-count line-label)))

(defun codex-ide--file-change-diff-folded-p (diff-text)
  "Return non-nil when DIFF-TEXT should start folded inline."
  (and (integerp codex-ide-diff-inline-fold-threshold)
       (> (codex-ide--diff-line-count diff-text)
          codex-ide-diff-inline-fold-threshold)))

(defun codex-ide--interactive-request-display-p (session-buffer)
  "Return non-nil when SESSION-BUFFER should be surfaced for approvals."
  (or codex-ide-buffer-display-when-approval-required
      (get-buffer-window session-buffer 0)))

(defun codex-ide--maybe-auto-open-file-change-diff
    (diff-text session-buffer &optional context)
  "Auto-open DIFF-TEXT for SESSION-BUFFER when configured for CONTEXT."
  (when (and (memq codex-ide-diff-auto-display-policy
                   '(always approval-only))
             (or (eq codex-ide-diff-auto-display-policy 'always)
                 (and (eq context 'approval)
                      (codex-ide--interactive-request-display-p session-buffer)))
             (stringp diff-text)
             (not (string-empty-p diff-text)))
    ;; Opening the standalone diff may select another window and switch the
    ;; current buffer. Keep approval/transcript rendering anchored where it was.
    (save-current-buffer
      (codex-ide-diff-open-buffer
       diff-text
       (codex-ide-diff-buffer-name-for-session session-buffer)
       (and (buffer-live-p session-buffer)
            (with-current-buffer session-buffer
              (when-let* ((session (codex-ide--session-for-buffer session-buffer)))
                (codex-ide-session-directory session))))
       :select nil))))

(cl-defun codex-ide--insert-file-change-diff-body
    (display-text &key keymap overlay overlay-property properties)
  "Insert DISPLAY-TEXT as a styled file-change diff body."
  (ignore keymap)
  (let ((start (point)))
    (dolist (line (split-string display-text "\n"))
      (codex-ide-renderer-insert-read-only
       (concat line "\n")
       (codex-ide--file-change-diff-face line)
       (append
        (list 'keymap codex-ide-diff-inline-body-map
              'help-echo "RET jumps to source"
              'codex-ide-diff-overlay overlay
              overlay-property overlay)
        properties)))
    (codex-ide-renderer-add-result-rail-overlays
     start (point) overlay)
    (cons start (point))))

(defun codex-ide--open-file-change-diff-overlay (overlay)
  "Open the dedicated diff buffer for file-change OVERLAY."
  (codex-ide-diff-open-buffer
   (codex-ide--item-result-text overlay)
   (overlay-get overlay :buffer-name)
   (overlay-get overlay :directory)))

(defun codex-ide--insert-approval-file-change-diff-widget
    (session item-id text)
  "Insert approval-local file-change diff TEXT for SESSION ITEM-ID.

The resulting expandable diff is owned by the surrounding approval block.  It
does not install the general transcript item-result overlay into ITEM-ID state."
  (when (and (stringp text)
             (not (string-empty-p text)))
    (let ((trimmed (string-trim-right text)))
      (unless (string-empty-p trimmed)
	(let* ((buffer (current-buffer))
	       (directory (codex-ide-session-directory session))
	       (display-text
	        (codex-ide-diff-data-display-text trimmed directory))
               (stats (codex-ide--file-change-diff-stats display-text))
               (folded (codex-ide--file-change-diff-folded-p trimmed))
               header-start
               header-end
	       body-start
	       body-end
	       overlay)
          (let ((inhibit-read-only t))
            (codex-ide--with-transcript-render-transaction-at
             (session buffer (point)
                      :local (codex-ide--local-transcript-insertion-p))
             (setq header-start (copy-marker (point)))
             (setq overlay (make-overlay (point) (point) buffer nil nil))
             (overlay-put overlay 'face 'codex-ide-command-output-face)
             (overlay-put overlay codex-ide-item-result-overlay-property overlay)
             (overlay-put overlay :session session)
             (overlay-put overlay :item-id item-id)
             (overlay-put overlay :item-type "fileChange")
             (overlay-put overlay :label "diff")
             (overlay-put overlay :header-prefix-function
                          #'codex-ide--file-change-diff-header-prefix-text)
             (overlay-put overlay :body-insert-function
                          #'codex-ide--insert-file-change-diff-body)
             (overlay-put overlay :open-function
                          #'codex-ide--open-file-change-diff-overlay)
             (overlay-put overlay :open-button-label "open diff")
             (overlay-put overlay :open-button-help
                          "Open this Codex diff in a dedicated diff buffer")
             (overlay-put overlay :toggle-help-echo "RET toggles this diff")
             (overlay-put overlay :toggle-button-help "Toggle this diff")
             (overlay-put overlay :buffer-name
                          (codex-ide-diff-buffer-name-for-session buffer))
             (overlay-put overlay :directory directory)
             (overlay-put overlay :diff-stats stats)
             (overlay-put overlay :result-full-text trimmed)
             (overlay-put overlay :display-text display-text)
             (overlay-put overlay :line-count (plist-get stats :line-count))
             (overlay-put overlay
                          :visible-line-count
                          (plist-get stats :line-count))
             (overlay-put overlay :truncated nil)
             (overlay-put overlay :folded folded)
             (overlay-put overlay :complete t)
             (overlay-put overlay 'invisible (and folded t))
             (overlay-put overlay :body-properties
                          (codex-ide--current-agent-text-properties))
             (codex-ide-renderer-insert-item-result-header
              overlay
              (codex-ide--file-change-diff-header-prefix-text overlay)
              #'codex-ide--toggle-item-result-overlay
              (codex-ide--item-result-open-function overlay)
              :keymap codex-ide-item-result-map
              :overlay-property codex-ide-item-result-overlay-property
              :toggle-help-echo (overlay-get overlay :toggle-help-echo)
              :toggle-button-help (overlay-get overlay :toggle-button-help)
              :open-button-label (overlay-get overlay :open-button-label)
              :open-button-help (overlay-get overlay :open-button-help)
              :open-button-keymap (codex-ide-nav-button-keymap))
             (setq header-end (copy-marker (point)))
             (setq body-start (copy-marker (point)))
             (setq body-end (copy-marker (point)))
             (overlay-put overlay :header-start header-start)
             (overlay-put overlay :header-end header-end)
             (overlay-put overlay :body-start body-start)
             (overlay-put overlay :body-end body-end)
             (codex-ide--freeze-region (marker-position header-start)
                                       (marker-position header-end))
             (unless folded
               (let ((body-range
                      (codex-ide--insert-file-change-diff-body
                       display-text
                       :keymap codex-ide-item-result-map
                       :overlay overlay
                       :overlay-property codex-ide-item-result-overlay-property
                       :properties (overlay-get overlay :body-properties))))
                 (set-marker body-start (car body-range))
                 (set-marker body-end (cdr body-range))
                 (codex-ide--freeze-region (car body-range) (cdr body-range))))
             (move-overlay overlay
                           (marker-position body-start)
                           (marker-position body-end))
             (codex-ide--maybe-auto-open-file-change-diff
              trimmed
              (codex-ide-session-buffer session)
              'approval)
             (codex-ide--transcript-render-context-note-position
              (marker-position body-end))
             overlay)))))))

(defun codex-ide--render-file-change-diff-text
    (session item-id text &optional context)
  "Render file-change diff TEXT for SESSION ITEM-ID.
CONTEXT is either nil for ordinary transcript rendering or `approval'."
  (when (and (stringp text)
             (not (string-empty-p text)))
    (let ((trimmed (string-trim-right text)))
      (unless (string-empty-p trimmed)
        (let* ((buffer (codex-ide-session-buffer session))
               (directory (codex-ide-session-directory session))
               (display-text
                (codex-ide-diff-data-display-text trimmed directory))
               (state (copy-tree (or (codex-ide--item-state session item-id) '())))
               (anchor (plist-get state :item-result-anchor-marker))
               (stats (codex-ide--file-change-diff-stats display-text)))
          (setq state (plist-put state :result-full-text trimmed))
          (setq state (plist-put state :item-result-label "diff"))
          (setq state (plist-put state :item-result-initial-folded
                                 (codex-ide--file-change-diff-folded-p trimmed)))
          (setq state (plist-put state :item-result-header-prefix-function
                                 #'codex-ide--file-change-diff-header-prefix-text))
          (setq state (plist-put state :item-result-body-insert-function
                                 #'codex-ide--insert-file-change-diff-body))
          (setq state (plist-put state :item-result-open-function
                                 #'codex-ide--open-file-change-diff-overlay))
          (setq state (plist-put state :item-result-open-button-label "open diff"))
          (setq state (plist-put state :item-result-open-button-help
                                 "Open this Codex diff in a dedicated diff buffer"))
          (setq state (plist-put state :item-result-toggle-help-echo
                                 "RET toggles this diff"))
          (setq state (plist-put state :item-result-toggle-button-help
                                 "Toggle this diff"))
          (setq state (plist-put state :item-result-buffer-name
                                 (codex-ide-diff-buffer-name-for-session buffer)))
          (setq state (plist-put state :item-result-directory
                                 directory))
          (setq state (plist-put state :item-result-stats stats))
          (unless (and (markerp anchor)
                       (eq (marker-buffer anchor) buffer))
            (with-current-buffer buffer
              (let ((inhibit-read-only t))
                (goto-char (codex-ide--transcript-insertion-position buffer))
                (setq state
                      (plist-put state :item-result-anchor-marker
                                 (copy-marker (point)))))))
          (codex-ide--put-item-state session item-id state)
          (when-let* ((overlay (codex-ide--ensure-item-result-block session item-id)))
            (overlay-put overlay :diff-stats stats)
            (overlay-put overlay :buffer-name
                         (codex-ide-diff-buffer-name-for-session buffer))
            (overlay-put overlay :directory directory)
            (overlay-put overlay :result-full-text trimmed)
            (overlay-put overlay :display-text display-text)
            (overlay-put overlay :line-count (plist-get stats :line-count))
            (overlay-put overlay :visible-line-count (plist-get stats :line-count))
            (overlay-put overlay :truncated nil)
            (overlay-put overlay :body-properties
                         (codex-ide--current-agent-text-properties))
            (overlay-put overlay :complete t)
            (codex-ide--set-item-result-header overlay)
            (codex-ide--set-item-result-body overlay display-text)
            (codex-ide--maybe-auto-open-file-change-diff trimmed buffer context)))))))

(defun codex-ide--summarize-item-start (item &optional command-analysis)
  "Build a one-line summary for ITEM start notifications.
COMMAND-ANALYSIS may supply the analysis for a command execution item."
  (let ((item-type (alist-get 'type item)))
    (pcase item-type
      ("commandExecution"
       (let ((analysis (or command-analysis
                           (codex-ide--command-analysis (alist-get 'command item)))))
         (or (plist-get analysis :read-summary)
             (plist-get analysis :search-summary)
             (format "Ran command: %s"
                     (codex-ide--command-summary-preview
                      (plist-get analysis :display-command))))))
      ("webSearch"
       (let* ((action (alist-get 'action item))
              (action-type (alist-get 'type action))
              (queries (codex-ide--web-search-queries item))
              (query-text (string-join queries " | ")))
         (pcase action-type
           ("openPage"
            (format "Opened page %s" (or (alist-get 'url action) "unknown page")))
           ("findInPage"
            (format "Searched in page %s for %s"
                    (or (alist-get 'url action) "unknown page")
                    (or (alist-get 'pattern action) "")))
           (_
            (if (string-empty-p query-text)
                "Searched the web"
              (format "Searched the web for %s" query-text))))))
      ("mcpToolCall"
       (format "Called %s/%s"
               (or (alist-get 'server item) "mcp")
               (or (alist-get 'tool item) "tool")))
      ("dynamicToolCall"
       (format "Called tool %s" (or (alist-get 'tool item) "tool")))
      ("collabToolCall"
       (format "Delegated with %s" (or (alist-get 'tool item) "collab tool")))
      ("collabAgentToolCall"
       (codex-ide--collab-agent-summary item))
      ("fileChange"
       (let ((count (length (or (alist-get 'changes item) '()))))
         (format "Prepared %d file change%s" count (if (= count 1) "" "s"))))
      ("contextCompaction"
       "Compacted conversation context")
      ("imageView"
       (format "Viewed image %s" (or (alist-get 'path item) "")))
      ("enteredReviewMode"
       "Entered review mode")
      (_ nil))))

(defun codex-ide--command-cwd-detail-visible-p (session cwd)
  "Return non-nil when CWD should be rendered for SESSION."
  (let ((session-directory (and session (codex-ide-session-directory session))))
    (or (not session-directory)
        (not (equal (codex-ide--normalize-directory cwd)
                    (codex-ide--normalize-directory session-directory))))))

(defun codex-ide--short-agent-thread-id (thread-id)
  "Return a compact display label for agent THREAD-ID."
  (cond
   ((not (stringp thread-id)) nil)
   ((string-empty-p (string-trim thread-id)) nil)
   (t
    (or (car (last (split-string (string-trim thread-id) "-" t)))
        (string-trim thread-id)))))

(defun codex-ide--collab-agent-action (item)
  "Return a human-readable action label for collab agent ITEM."
  (pcase (alist-get 'tool item)
    ("spawnAgent" "Spawned sub-agent")
    ("wait" "Waited for sub-agents")
    ("closeAgent" "Closed sub-agent")
    (tool (format "Ran sub-agent tool %s" (or tool "unknown")))))

(defun codex-ide--collab-agent-status-text (status)
  "Return a compact display string for collab agent STATUS."
  (pcase status
    ("inProgress" "in progress")
    ((or "completed" "failed" "cancelled") status)
    (_ (or status "unknown"))))

(defun codex-ide--collab-agent-summary (item)
  "Return a one-line summary for collab agent ITEM."
  (format "%s (%s)"
          (codex-ide--collab-agent-action item)
          (codex-ide--collab-agent-status-text (alist-get 'status item))))

(defun codex-ide--collab-agent-states (item)
  "Return sorted agent state entries for collab agent ITEM."
  (let (entries)
    (dolist (entry (alist-get 'agentsStates item))
      (push entry entries))
    (sort entries
          (lambda (left right)
            (string< (format "%s" (car left))
                     (format "%s" (car right)))))))

(defun codex-ide--collab-agent-state-status (state)
  "Return the status string from collab agent STATE."
  (codex-ide--collab-agent-status-text
   (and (listp state) (alist-get 'status state))))

(defun codex-ide--collab-agent-receiver-summary (item)
  "Return a compact receiver-thread summary for collab agent ITEM."
  (let ((receivers (delq nil
                         (mapcar #'codex-ide--short-agent-thread-id
                                 (or (alist-get 'receiverThreadIds item)
                                     '())))))
    (cond
     ((null receivers) "none")
     ((= (length receivers) 1) (car receivers))
     (t (format "%d agents: %s"
                (length receivers)
                (string-join receivers ", "))))))

(defun codex-ide--collab-agent-prompt-summary (prompt)
  "Return a compact prompt summary for collab agent PROMPT."
  (when (and (stringp prompt)
             (not (string-empty-p (string-trim prompt))))
    (let ((single-line
           (replace-regexp-in-string "[\n\t ]+" " " (string-trim prompt))))
      (if (> (length single-line) 120)
          (concat (substring single-line 0 117) "...")
        single-line))))

(defun codex-ide--collab-agent-final-message-entries (item)
  "Return sorted final-message entries for collab agent ITEM."
  (delq nil
        (mapcar
         (lambda (entry)
           (let ((message (and (listp (cdr entry))
                               (alist-get 'message (cdr entry)))))
             (when (and (stringp message)
                        (not (string-empty-p (string-trim message))))
               (cons (car entry) message))))
         (codex-ide--collab-agent-states item))))

(defun codex-ide--collab-agent-final-messages-text (item)
  "Return formatted final sub-agent messages for collab agent ITEM."
  (when-let* ((entries (codex-ide--collab-agent-final-message-entries item)))
    (mapconcat
     (lambda (entry)
       (format "Sub-agent %s\n%s"
               (or (codex-ide--short-agent-thread-id (car entry))
                   (format "%s" (car entry)))
               (string-trim-right (cdr entry))))
     entries
     "\n\n")))

(defun codex-ide--collab-agent-buffer-name (session thread-id)
  "Return the buffer name for sub-agent THREAD-ID in SESSION."
  (let* ((directory (and session (codex-ide-session-directory session)))
         (project (and directory
                       (file-name-nondirectory
                        (directory-file-name directory)))))
    (format "*codex-sub-agent[%s:%s]*"
            (or project "session")
            (or (codex-ide--short-agent-thread-id thread-id)
                "agent"))))

(defun codex-ide--open-collab-agent-message-buffer
    (session parent-item-id thread-id message)
  "Open a full final-message buffer for sub-agent THREAD-ID."
  (unless (and (stringp message)
               (not (string-empty-p (string-trim message))))
    (user-error "No sub-agent message available"))
  (let ((buffer (get-buffer-create
                 (codex-ide--collab-agent-buffer-name session thread-id))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Sub-agent %s\n"
                        (or (codex-ide--short-agent-thread-id thread-id)
                            (format "%s" thread-id))))
        (when parent-item-id
          (insert (format "Parent item: %s\n" parent-item-id)))
        (insert "\n" (string-trim-right message) "\n")
        (goto-char (point-min))
        (special-mode)
        (setq-local buffer-undo-list t)
        (when (bound-and-true-p visual-line-mode)
          (visual-line-mode -1))
        (when (bound-and-true-p font-lock-mode)
          (font-lock-mode -1))))
    (pop-to-buffer buffer)))

(defun codex-ide--append-agent-detail-action-line
    (buffer text button-label callback help-echo)
  "Append agent detail TEXT to BUFFER with an action button."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (codex-ide--session-for-buffer buffer))
             (restore-point (codex-ide--input-point-marker session))
             (moving (and (= (point) (point-max)) (not restore-point)))
             (active-boundary (codex-ide--active-input-boundary-marker buffer))
             (target-marker (codex-ide--item-detail-target-marker buffer))
             (insertion-position
              (if target-marker
                  (marker-position target-marker)
                (codex-ide--transcript-insertion-position buffer)))
             (advance-active-boundary
              (and active-boundary
                   (= insertion-position (marker-position active-boundary))))
             range)
        (codex-ide--with-transcript-render-transaction-at
         (session buffer insertion-position)
         (codex-ide--maybe-save-transcript-position
          insertion-position
          (codex-ide-renderer-append-to-buffer
           ""
           :insertion-point insertion-position
           :restore-point restore-point
           :preserve-point t
           :move-point-to-end moving
           :after-insert
           (lambda (_start _end inserted-at)
             (let ((start inserted-at)
                   (props (codex-ide--current-agent-text-properties)))
               (goto-char inserted-at)
               (insert (propertize
                        (string-trim-right
                         (codex-ide--item-detail-line text))
                        'face 'codex-ide-item-detail-face
                        'font-lock-face 'codex-ide-item-detail-face
                        'rear-nonsticky t
                        'front-sticky t))
               (add-text-properties
                start
                (point)
                (codex-ide--item-detail-text-properties props))
               (insert
                (propertize
                 " "
                 'face 'codex-ide-item-detail-face
                 codex-ide-transcript-detail-kind-property
                 codex-ide-transcript-item-detail-kind))
               (codex-ide-renderer-insert-action-button
                button-label
                callback
                help-echo
                (codex-ide-nav-button-keymap)
                (codex-ide--item-detail-text-properties props))
               (insert
                (propertize
                 "\n"
                 'face 'codex-ide-item-detail-face
                 codex-ide-transcript-detail-kind-property
                 codex-ide-transcript-item-detail-kind))
               (setq range (cons start (point)))
               (when target-marker
                 (set-marker target-marker (point)))
               (codex-ide--freeze-region start (point))
               (codex-ide--finish-transcript-append
                buffer
                inserted-at
                (point)
                active-boundary
                advance-active-boundary
                session))))))
        range))))

(defun codex-ide--render-collab-agent-details
    (buffer item &optional completion session item-id)
  "Render collab agent ITEM details into BUFFER.
When COMPLETION is non-nil, render completion-specific state details."
  (let (rendered-lines)
    (cl-labels
        ((append-detail
           (text face)
           (let ((range
                  (codex-ide--append-item-detail-text
                   buffer
                   (codex-ide--item-detail-line text)
                   (or face 'codex-ide-item-detail-face))))
             (push range rendered-lines))))
      (append-detail
       (format "status: %s"
               (codex-ide--collab-agent-status-text (alist-get 'status item)))
       (if (equal (alist-get 'status item) "failed") 'error nil))
      (append-detail
       (format "receivers: %s"
               (codex-ide--collab-agent-receiver-summary item))
       nil)
      (when (and completion
                 (equal (alist-get 'tool item) "spawnAgent"))
        (let ((model (alist-get 'model item))
              (effort (alist-get 'reasoningEffort item)))
          (when (and (stringp model)
                     (not (string-empty-p (string-trim model))))
            (append-detail
             (format "config: %s%s"
                     model
                     (if (and (stringp effort)
                              (not (string-empty-p (string-trim effort))))
                         (format " (%s)" effort)
                       ""))
             nil))))
      (when-let* ((prompt (and (not completion)
                               (codex-ide--collab-agent-prompt-summary
                                (alist-get 'prompt item)))))
        (append-detail (format "prompt: %s" prompt) nil))
      (when completion
        (dolist (entry (codex-ide--collab-agent-states item))
          (let* ((thread-id (car entry))
                 (state (cdr entry))
                 (message (and (listp state) (alist-get 'message state)))
                 (agent-label (or (codex-ide--short-agent-thread-id thread-id)
                                  (format "%s" thread-id)))
                 (text (format "agent %s: %s%s"
                               agent-label
                               (codex-ide--collab-agent-state-status state)
                               (if message
                                   " (message available)"
                                 ""))))
            (if (and (stringp message)
                     (not (string-empty-p (string-trim message)))
                     session)
                (push
                 (codex-ide--append-agent-detail-action-line
                  buffer
                  text
                  "open"
                  (lambda ()
                    (codex-ide--open-collab-agent-message-buffer
                     session
                     item-id
                     thread-id
                     message))
                  "Open this sub-agent message in a separate buffer")
                 rendered-lines)
              (append-detail text nil))))))
    (nreverse rendered-lines)))

(defun codex-ide--render-item-start-details (session item command-analysis)
  "Render detail lines for ITEM in SESSION using COMMAND-ANALYSIS when present."
  (let ((buffer (codex-ide-session-buffer session))
        (item-type (alist-get 'type item)))
    (pcase item-type
      ("commandExecution"
       (unless (or (plist-get command-analysis :read-summary)
                   (plist-get command-analysis :search-summary))
         (codex-ide--append-shell-command-detail
          buffer (plist-get command-analysis :display-command)))
       (when-let* ((cwd (alist-get 'cwd item))
                   ((codex-ide--command-cwd-detail-visible-p session cwd)))
         (codex-ide--append-item-detail-text
          buffer
          (codex-ide--item-detail-line
           (format "cwd: %s" (abbreviate-file-name cwd))))))
      ("webSearch"
       (codex-ide--render-web-search-details session item))
      ("mcpToolCall"
       (when-let* ((arguments (alist-get 'arguments item)))
         (codex-ide--append-item-detail-text
          buffer
          (codex-ide--item-detail-line
           (format "args: %s" (json-encode arguments))))))
      ("dynamicToolCall"
       (when-let* ((arguments (alist-get 'arguments item)))
         (codex-ide--append-item-detail-text
          buffer
          (codex-ide--item-detail-line
           (format "args: %s" (json-encode arguments))))))
      ("collabAgentToolCall"
       (codex-ide--render-collab-agent-details buffer item nil session
                                               (alist-get 'id item)))
      ("fileChange"
       (dolist (change (or (alist-get 'changes item) '()))
         (codex-ide--append-item-detail-text
          buffer
          (codex-ide--item-detail-line
           (format "%s %s"
                   (or (alist-get 'kind change) "change")
                   (or (alist-get 'path change) "unknown"))))))
      ("imageView"
       (when-let* ((path (alist-get 'path item)))
         (codex-ide--append-item-detail-text
          buffer
          (codex-ide--item-detail-line path)))))))

(defun codex-ide--render-item-start (&optional session item)
  "Render a newly started ITEM for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let* ((buffer (codex-ide-session-buffer session))
         (item-id (alist-get 'id item))
         (item-type (alist-get 'type item))
         (command-analysis
          (when (equal item-type "commandExecution")
            (codex-ide--command-analysis (alist-get 'command item))))
         (summary (codex-ide--summarize-item-start item command-analysis))
         (existing-state (copy-sequence
                          (or (codex-ide--item-state session item-id) '()))))
    (let ((codex-ide--current-agent-item-type item-type))
      (when summary
        (unless (codex-ide-session-output-prefix-inserted session)
          (codex-ide--begin-turn-display session))
        (codex-ide--clear-pending-output-indicator session)
        (codex-ide--ensure-output-spacing buffer)
        (codex-ide--append-agent-text
         buffer
         (format "* %s\n" summary)
         'codex-ide-item-summary-face)
        (let* ((detail-marker
                (codex-ide--append-item-detail-footer buffer))
               (rendered-detail-lines
                (let ((codex-ide--current-item-detail-marker detail-marker))
                  (codex-ide--render-item-start-details
                   session item command-analysis))))
          (let ((state existing-state))
            (setq state (plist-put state :type item-type))
            (setq state (plist-put state :item item))
            (setq state (plist-put state :summary summary))
            (setq state (plist-put state :item-detail-marker detail-marker))
            (when rendered-detail-lines
              (setq state
                    (plist-put state
                               :rendered-detail-lines
                               rendered-detail-lines)))
            (setq state
                  (plist-put
                   state
                   :search-request
                   (plist-get command-analysis :search-request)))
            (setq state (plist-put state :details-rendered t))
            (when (member item-type
                          '("commandExecution" "mcpToolCall" "fileChange"
                            "webSearch" "collabAgentToolCall"))
              ;; Keep delayed per-item output inside this item's detail region,
              ;; before the compact-hideable footer newline.
              (setq state
                    (plist-put state
                               :item-result-anchor-marker
                               (and (markerp detail-marker)
                                    (copy-marker detail-marker t)))))
            (setq state
                  (plist-put state
                             :item-result-label
                             (pcase item-type
                               ("mcpToolCall" "result")
                               ("fileChange" "diff")
                               ("collabAgentToolCall" "messages")
                               (_ "output"))))
            (when (equal item-type "commandExecution")
              (setq state
                    (plist-put state
                               :command-output-anchor-marker
                               (and (markerp detail-marker)
                                    (copy-marker detail-marker t)))))
            (setq state (plist-put state :saw-output nil))
            (codex-ide--put-item-state session item-id state))
          (when (plist-get (codex-ide--item-state session item-id)
                           :pending-output-p)
            (codex-ide--render-command-output-state session item-id)
            (codex-ide--put-item-state
             session
             item-id
             (plist-put (codex-ide--item-state session item-id)
                        :pending-output-p nil)))))
      (when (and (not summary)
                 (equal item-type "reasoning"))
        (unless (codex-ide-session-output-prefix-inserted session)
          (codex-ide--begin-turn-display session nil t))
        (codex-ide--replace-pending-output-indicator
         session
         "Reasoning...\n")))))

(defun codex-ide--render-plan-delta (&optional session params)
  "Render a plan delta PARAMS for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((delta (or (alist-get 'delta params) ""))
        (buffer (codex-ide-session-buffer session)))
    (let ((codex-ide--current-agent-item-type "plan"))
      (unless (string-empty-p delta)
        (unless (codex-ide-session-output-prefix-inserted session)
          (codex-ide--begin-turn-display session))
        (codex-ide--clear-pending-output-indicator session)
        (codex-ide--ensure-output-spacing buffer)
        (codex-ide--append-agent-text
         buffer
         (format "* Plan: %s\n" delta)
         'font-lock-doc-face)))))

(defun codex-ide--reasoning-summary-entry (state summary-index)
  "Return reasoning summary entry from STATE for SUMMARY-INDEX."
  (alist-get summary-index (plist-get state :reasoning-summaries) nil nil #'equal))

(defun codex-ide--put-reasoning-summary-entry (state summary-index entry)
  "Store reasoning summary ENTRY in STATE for SUMMARY-INDEX."
  (let* ((summaries (copy-tree (plist-get state :reasoning-summaries)))
         (existing (assoc summary-index summaries)))
    (if existing
        (setcdr existing entry)
      (push (cons summary-index entry) summaries))
    (plist-put state :reasoning-summaries summaries)))

(defun codex-ide--render-reasoning-summary-entry
    (buffer text start-marker end-marker)
  "Render reasoning summary TEXT in BUFFER between START-MARKER and END-MARKER."
  (with-current-buffer buffer
    (let* ((session (codex-ide--session-for-buffer buffer))
           (active-boundary (codex-ide--active-input-boundary-marker buffer))
           (restore-point (codex-ide--input-point-marker session))
           (moving (= (point) (point-max)))
           (start (marker-position start-marker)))
      (codex-ide--with-transcript-render-transaction-at
       (session buffer start)
       (codex-ide--maybe-save-transcript-position
        start
        (codex-ide--without-undo-recording
         (let ((inhibit-read-only t))
           (delete-region start (marker-position end-marker))
           (goto-char start)
           (insert (propertize (format "* Reasoning: %s\n" text)
                               'face 'shadow
                               'font-lock-face 'shadow
                               'rear-nonsticky t
                               'front-sticky t))
           (add-text-properties start (point)
                                (codex-ide--current-agent-text-properties))
           (codex-ide--freeze-region start (point))
           (set-marker end-marker (point))
           (when (and active-boundary
                      (= (marker-position active-boundary) start))
             (set-marker active-boundary (point)))
           (codex-ide--transcript-render-context-note-position
            (if (and active-boundary
                     (marker-buffer active-boundary))
                (marker-position active-boundary)
              (marker-position end-marker)))
           (if restore-point
               (codex-ide--restore-input-point-marker restore-point)
             (when moving
               (goto-char (point-max)))))))))))

(defun codex-ide--render-reasoning-delta (&optional session params)
  "Render a reasoning summary delta PARAMS for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let* ((delta (or (alist-get 'delta params)
                    (alist-get 'text params)
                    ""))
         (item-id (alist-get 'itemId params))
         (summary-index (or (alist-get 'summaryIndex params) 0))
         (buffer (codex-ide-session-buffer session)))
    (let ((codex-ide--current-agent-item-type "reasoning"))
      (unless (string-empty-p delta)
        (unless (codex-ide-session-output-prefix-inserted session)
          (codex-ide--begin-turn-display session))
        (codex-ide--clear-pending-output-indicator session)
        (if (not item-id)
            (progn
              (codex-ide--ensure-output-spacing buffer)
              (codex-ide--append-agent-text
               buffer
               (format "* Reasoning: %s\n" delta)
               'shadow))
          (let* ((state (copy-tree (or (codex-ide--item-state session item-id) '())))
                 (entry (copy-tree
                         (or (codex-ide--reasoning-summary-entry state summary-index)
                             '())))
                 (start-marker (plist-get entry :start-marker))
                 (end-marker (plist-get entry :end-marker))
                 (text (concat (or (plist-get entry :text) "") delta)))
            (unless (and (markerp start-marker)
                         (markerp end-marker)
                         (eq (marker-buffer start-marker) buffer)
                         (eq (marker-buffer end-marker) buffer))
              (codex-ide--ensure-output-spacing buffer)
              (with-current-buffer buffer
                (let ((inhibit-read-only t))
                  (goto-char (codex-ide--transcript-insertion-position buffer))
                  (setq start-marker (copy-marker (point)))
                  (setq end-marker (copy-marker (point) t)))))
            (codex-ide--render-reasoning-summary-entry
             buffer text start-marker end-marker)
            (setq entry (plist-put entry :text text))
            (setq entry (plist-put entry :start-marker start-marker))
            (setq entry (plist-put entry :end-marker end-marker))
            (codex-ide--put-item-state
             session
             item-id
             (codex-ide--put-reasoning-summary-entry state summary-index entry))))))))

(defun codex-ide--render-review-result (session review)
  "Render completed REVIEW text as primary transcript output in SESSION."
  (let ((buffer (codex-ide-session-buffer session)))
    (when (and (buffer-live-p buffer)
               (stringp review)
               (not (string-blank-p review)))
      (unless (codex-ide-session-output-prefix-inserted session)
        (codex-ide--begin-turn-display session))
      (codex-ide--clear-pending-output-indicator session)
      (codex-ide--ensure-output-spacing buffer)
      (codex-ide--append-agent-text buffer "Review results\n\n" 'bold)
      (let ((range (codex-ide--append-agent-text
                    buffer
                    (if (string-suffix-p "\n" review) review (concat review "\n"))
                    'codex-ide-review-result-face)))
        (with-current-buffer buffer
          (codex-ide--maybe-render-markdown-region (car range) (cdr range) t))))))

(defun codex-ide--render-item-completion (&optional session item)
  "Render any completion-only details for ITEM in SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let* ((item-id (alist-get 'id item))
         (buffer (codex-ide-session-buffer session))
         (state (codex-ide--item-state session item-id))
         (item-type (alist-get 'type item))
         (status (alist-get 'status item)))
    (let ((codex-ide--current-agent-item-type item-type)
          (codex-ide--current-item-detail-marker
           (plist-get state :item-detail-marker)))
      (pcase item-type
        ("agentMessage"
         (codex-ide--render-current-agent-message-markdown session item-id t))
        ("commandExecution"
         (let ((output-text (or (codex-ide--command-output-state-full-text state)
                                (alist-get 'aggregatedOutput item))))
           (codex-ide--complete-command-output-block session item-id output-text)
           (codex-ide--render-command-completion-details
            session item output-text)))
        ("mcpToolCall"
         (when-let* ((result-text (codex-ide--mcp-result-text item)))
           (let ((state (or (codex-ide--item-state session item-id) '()))
                 (display-text
                  (codex-ide--mcp-result-display-text result-text)))
             (codex-ide--put-item-state
              session
              item-id
              (plist-put
               (plist-put state :result-full-text result-text)
               :result-display-text display-text)))
           (codex-ide--complete-item-result-block session item-id result-text))
         (when-let* ((error-info (alist-get 'error item)))
           (codex-ide--append-item-detail-text
            buffer
            (codex-ide--item-detail-line
             (format "error: %s"
                     (or (alist-get 'message error-info) error-info)))
            'error)))
        ("dynamicToolCall"
         (when (eq (alist-get 'success item) :json-false)
           (codex-ide--append-item-detail-text
            buffer
            (codex-ide--item-detail-line "tool call failed")
            'error)))
        ("collabAgentToolCall"
         (progn
           (when state
             (let ((rendered-lines
                    (codex-ide--render-collab-agent-details
                     buffer
                     item
                     t
                     session
                     item-id)))
               (when rendered-lines
                 (codex-ide--put-item-state
                  session
                  item-id
                  (plist-put
                   state
                   :rendered-detail-lines
                   (append (plist-get state :rendered-detail-lines)
                           rendered-lines))))))
           (when-let* ((messages-text
                        (codex-ide--collab-agent-final-messages-text item)))
             (let ((state (or (codex-ide--item-state session item-id) '())))
               (codex-ide--put-item-state
                session
                item-id
                (plist-put state :result-display-text messages-text)))
             (codex-ide--complete-item-result-block
              session
              item-id
              messages-text))))
        ("webSearch"
         (let* ((state (or state '()))
                (rendered-lines
                 (codex-ide--render-web-search-details
                  session
                  item
                  (plist-get state :item)
                  t
                  (plist-get state :item-result-anchor-marker)
                  (plist-get state :rendered-detail-lines))))
           (when rendered-lines
             (codex-ide--put-item-state
              session
              item-id
              (plist-put
               state
               :rendered-detail-lines
               (append (plist-get state :rendered-detail-lines)
                       rendered-lines))))))
        ("fileChange"
         (let ((diff-text (codex-ide--file-change-diff-text item))
               (streamed-diff (plist-get state :diff-text))
               (approval-rendered-items
                (codex-ide--session-metadata-get
                 session
                 :approval-file-change-diff-rendered-items)))
           (unless (or (plist-get state :approval-diff-rendered)
                       (and approval-rendered-items
                            (gethash item-id approval-rendered-items)))
             (codex-ide--render-file-change-diff-text
              session
              item-id
              (if (and (stringp diff-text)
                       (not (string-empty-p diff-text)))
                  diff-text
                streamed-diff)))))
        ("exitedReviewMode"
         (codex-ide--render-review-result session (alist-get 'review item)))))
    (codex-ide--clear-item-state session item-id)))

(defun codex-ide--ensure-agent-message-prefix (&optional session item-id)
  "Ensure the assistant message prefix has been inserted for ITEM-ID in SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (codex-ide-session-buffer session)))
    (unless (and (equal item-id (codex-ide-session-current-message-item-id session))
                 (codex-ide-session-current-message-prefix-inserted session))
      (unless (codex-ide-session-output-prefix-inserted session)
        (codex-ide--begin-turn-display session))
      (codex-ide--clear-pending-output-indicator session)
      (codex-ide--ensure-output-spacing buffer)
      (codex-ide--append-output-separator buffer)
      (codex-ide--append-agent-text buffer "\n")
      (setf (codex-ide-session-current-message-start-marker session)
            (with-current-buffer buffer
              (copy-marker (codex-ide--agent-message-render-end buffer))))
      (codex-ide--session-metadata-put
       session
       :agent-message-stream-render-start-marker
       (copy-marker (codex-ide-session-current-message-start-marker session)))
      (setf (codex-ide-session-current-message-item-id session) item-id
            (codex-ide-session-current-message-prefix-inserted session) t))))

(defun codex-ide--render-current-agent-message-markdown
    (&optional session item-id allow-trailing-tables)
  "Render the current assistant message for SESSION.
When ITEM-ID is non-nil, render only when it matches SESSION's current message."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (and (buffer-live-p buffer)
               (or (null item-id)
                   (equal item-id
                          (codex-ide-session-current-message-item-id session))))
      (when-let* ((message-start
                   (codex-ide-session-current-message-start-marker session)))
        (when (eq (marker-buffer message-start) buffer)
          (with-current-buffer buffer
            (let* ((stream-marker
                    (codex-ide--session-metadata-get
                     session
                     :agent-message-stream-render-start-marker))
                   (render-start
                    (if (and (markerp stream-marker)
                             (eq (marker-buffer stream-marker) buffer))
                        (marker-position stream-marker)
                      (marker-position message-start)))
                   (message-end (codex-ide--agent-message-render-end buffer)))
              (when (< render-start message-end)
                (codex-ide--maybe-render-markdown-region
                 render-start
                 message-end
                 allow-trailing-tables))))
          (codex-ide--session-metadata-put
           session
           :agent-message-stream-render-start-marker
           nil))))))

(defun codex-ide--streaming-deferred-markdown-start (session buffer)
  "Return the deferred Markdown reveal start for SESSION in BUFFER."
  (let ((message-start (codex-ide-session-current-message-start-marker session))
        (stream-start (codex-ide--session-metadata-get
                       session
                       :agent-message-stream-render-start-marker)))
    (cond
     ((and (markerp message-start)
           (eq (marker-buffer message-start) buffer))
      (marker-position message-start))
     ((and (markerp stream-start)
           (eq (marker-buffer stream-start) buffer))
      (marker-position stream-start))
     (t
      (with-current-buffer buffer
        (point-min))))))

(cl-defun codex-ide--reveal-streaming-deferred-markdown-range
    (session start end &key cancel-timer)
  "Reveal SESSION deferred streaming Markdown between START and END.
When CANCEL-TIMER is non-nil, cancel the renderer's pending deferred reveal
timer before revealing."
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((bounded-start (max (point-min) (min start (point-max))))
              (bounded-end (max (point-min) (min end (point-max)))))
          (when (< bounded-start bounded-end)
            (codex-ide--with-transcript-render-transaction-at
             (session buffer bounded-start)
             (if cancel-timer
                 (codex-ide-renderer-reveal-streaming-deferred-markdown
                  bounded-start
                  bounded-end)
               (codex-ide-renderer-clear-streaming-deferred-markdown
                bounded-start
                bounded-end))
             (codex-ide--transcript-render-context-note-position
              bounded-end)))
          t)))))

(defun codex-ide--reveal-streaming-deferred-markdown-in-buffer (buffer)
  "Reveal deferred streaming Markdown in transcript BUFFER.
Return non-nil when BUFFER is a Codex transcript and the reveal was handled."
  (when-let* ((session (and (buffer-live-p buffer)
                            (codex-ide--session-for-buffer buffer))))
    (with-current-buffer buffer
      (codex-ide--reveal-streaming-deferred-markdown-range
       session
       (codex-ide--streaming-deferred-markdown-start session buffer)
       (point-max)))))

(setq codex-ide-renderer-streaming-deferred-reveal-function
      #'codex-ide--reveal-streaming-deferred-markdown-in-buffer)

(defun codex-ide--close-current-message-streaming-markdown (&optional session)
  "Reveal delayed streaming markdown for SESSION and close stream state."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((buffer (and session (codex-ide-session-buffer session))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((message-start
                (codex-ide-session-current-message-start-marker session))
               (stream-start
                (codex-ide--session-metadata-get
                 session
                 :agent-message-stream-render-start-marker))
	       (start-marker
	        (if (and (markerp message-start)
	                 (eq (marker-buffer message-start) buffer))
	            message-start
	          stream-start)))
          (when (and (markerp start-marker)
                     (eq (marker-buffer start-marker) buffer))
            (codex-ide--reveal-streaming-deferred-markdown-range
             session
             (marker-position start-marker)
             (codex-ide--agent-message-render-end buffer)
             :cancel-timer t))
          (when (markerp stream-start)
            (set-marker stream-start nil))
          (codex-ide--session-metadata-put
           session
           :agent-message-stream-render-start-marker
           nil))))))

(defun codex-ide--render-session-error (session values &optional prefix face)
  "Render session error VALUES for SESSION with PREFIX using FACE."
  (let* ((detail (apply #'codex-ide--extract-error-text values))
         (classification (apply #'codex-ide--classify-session-error values))
         (summary (codex-ide--format-session-error-summary classification prefix))
         (guidance (plist-get classification :guidance))
         (buffer (codex-ide-session-buffer session)))
    (codex-ide-log-message session "%s" summary)
    (unless (string-empty-p detail)
      (codex-ide-log-message session "  %s" detail))
    (when guidance
      (codex-ide-log-message session "%s" guidance))
    (setf (codex-ide-session-status session) "error")
    (codex-ide--update-header-line session)
    (codex-ide--clear-pending-output-indicator session)
    (codex-ide--append-to-buffer buffer (format "\n%s\n" summary) (or face 'error))
    (unless (string-empty-p detail)
      (let ((codex-ide--current-agent-item-type "error"))
        (codex-ide--append-item-detail-text
         buffer
         (codex-ide--item-detail-line detail))))
    (when guidance
      (codex-ide--append-to-buffer buffer (format "%s\n" guidance) (or face 'error)))
    classification))

(defun codex-ide--reopen-input-after-submit-error (&optional session prompt err)
  "Show ERR for SESSION and reopen a prompt seeded with PROMPT."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (setf (codex-ide-session-current-turn-id session) nil
        (codex-ide-session-current-message-item-id session) nil
        (codex-ide-session-current-message-prefix-inserted session) nil
        (codex-ide-session-current-message-start-marker session) nil
        (codex-ide-session-output-prefix-inserted session) nil
        (codex-ide-session-item-states session) (make-hash-table :test 'equal)
        (codex-ide-session-status session) "idle")
  (codex-ide--clear-pending-output-indicator session)
  (codex-ide--update-header-line session)
  (codex-ide--append-to-buffer
   (codex-ide-session-buffer session)
   (format "\n[Submit failed] %s\n\n" (error-message-string err))
   'error)
  (codex-ide--insert-input-prompt session prompt))

(defun codex-ide--finish-turn (&optional session closing-note)
  "Reset SESSION after a turn and reopen the prompt.
When CLOSING-NOTE is non-nil, append it before restoring the prompt."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let ((buffer (codex-ide-session-buffer session))
        (turn-id (codex-ide-session-current-turn-id session))
        (queued-prompt (codex-ide--session-metadata-get
                        session
                        :queued-prompts))
        (active-prompt (codex-ide--input-prompt-active-p session)))
    (codex-ide--clear-pending-output-indicator session)
    (codex-ide--close-current-message-streaming-markdown session)
    (when closing-note
      (codex-ide--append-to-buffer buffer (format "\n%s\n" closing-note) 'warning))
    (when active-prompt
      (codex-ide--ensure-active-input-prompt-spacing session))
    (codex-ide-usage-append-transcript-notification session)
    (setf (codex-ide-session-current-turn-id session) nil
          (codex-ide-session-current-message-item-id session) nil
          (codex-ide-session-current-message-prefix-inserted session) nil
          (codex-ide-session-current-message-start-marker session) nil
          (codex-ide-session-output-prefix-inserted session) nil
          (codex-ide-session-item-states session) (make-hash-table :test 'equal)
          (codex-ide-session-interrupt-requested session) nil)
    (codex-ide--set-session-status session "idle" 'turn-completed)
    (codex-ide--update-header-line session)
    (codex-ide--run-session-event
     'turn-completed
     session
     :turn-id turn-id
     :closing-note closing-note)
    (cond
     ((and active-prompt queued-prompt)
      (codex-ide--refresh-running-input-display session))
     (active-prompt
      (codex-ide--delete-running-input-list session))
     (queued-prompt
      nil)
     (t
      (codex-ide--append-to-buffer buffer "\n\n")
      (codex-ide--insert-input-prompt session)))
    (when (codex-ide--input-prompt-active-p session)
      (codex-ide--refresh-input-placeholder session))))

(defun codex-ide--thread-read-display-user-text (text)
  "Normalize stored user TEXT for transcript display."
  (when (stringp text)
    (let ((display-text (string-trim (codex-ide--strip-emacs-context-prefix text))))
      (unless (string-empty-p display-text)
        display-text))))

(defun codex-ide--append-restored-user-message (session text)
  "Append restored user TEXT to SESSION like a submitted prompt."
  (let ((buffer (codex-ide-session-buffer session))
        (display-text (codex-ide--thread-read-display-user-text text)))
    (when (and (buffer-live-p buffer)
               (stringp display-text)
               (not (string-empty-p display-text)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (codex-ide--with-transcript-render-transaction (session buffer)
							 (codex-ide-renderer-insert-restored-user-message display-text))))
      t)))

(defun codex-ide--append-restored-agent-message (session item)
  "Append restored agent ITEM to SESSION through the live agent render path."
  (let* ((buffer (codex-ide-session-buffer session))
         (item-id (or (alist-get 'id item) "restored-agent-message"))
         (text (codex-ide--thread-read--message-text item)))
    (when (and (buffer-live-p buffer)
               (stringp text)
               (not (string-empty-p (string-trim text))))
      (let ((codex-ide--current-agent-item-type "agentMessage"))
        (codex-ide--ensure-agent-message-prefix session item-id)
        (codex-ide--append-agent-text buffer text)
        (codex-ide--render-item-completion session item))
      t)))

(defun codex-ide--render-command-completion-details
    (session item output-text)
  "Render command ITEM completion details for SESSION."
  (let* ((buffer (codex-ide-session-buffer session))
         (item-id (alist-get 'id item))
         (state (codex-ide--item-state session item-id))
         (search-request (plist-get state :search-request))
         (exit-code (alist-get 'exitCode item))
         (status (alist-get 'status item)))
    (cond
     (search-request
      (when-let* ((hit-count (or (codex-ide--count-search-output-hits
                                  (or output-text ""))
                                 (and (equal exit-code 1) 0))))
        (codex-ide--append-item-detail-text
         buffer
         (codex-ide--item-detail-line
          (codex-ide--format-hit-count hit-count))
         'codex-ide-item-detail-face))
      (when (and (equal status "failed")
                 (not (equal exit-code 1)))
        (codex-ide--append-item-detail-text
         buffer
         (codex-ide--item-detail-line
          (format "failed%s"
                  (if exit-code
                      (format " with exit code %s" exit-code)
                    "")))
         'error)))
     ((equal status "failed")
      (codex-ide--append-item-detail-text
       buffer
       (codex-ide--item-detail-line
        (format "failed%s"
                (if exit-code
                    (format " with exit code %s" exit-code)
                  "")))
       'error))
     ((equal status "declined")
      (codex-ide--append-item-detail-text
       buffer
       (codex-ide--item-detail-line "declined")
       'warning)))))

(defun codex-ide--render-restored-command-completion (session item)
  "Render restored command ITEM completion for SESSION lazily."
  (let* ((item-id (alist-get 'id item))
         (output-text (alist-get 'aggregatedOutput item))
         (codex-ide--current-agent-item-type "commandExecution"))
    (codex-ide--complete-restored-item-result-block-lazily
     session item-id output-text)
    (codex-ide--render-command-completion-details
     session item output-text)
    (codex-ide--clear-item-state session item-id)
    t))

(defun codex-ide--render-restored-mcp-completion (session item)
  "Render restored MCP ITEM completion for SESSION lazily."
  (let* ((item-id (alist-get 'id item))
         (result-text (codex-ide--mcp-result-text item))
         (error-info (alist-get 'error item))
         (codex-ide--current-agent-item-type "mcpToolCall"))
    (codex-ide--complete-restored-item-result-block-lazily
     session item-id result-text)
    (when error-info
      (codex-ide--append-agent-text
       (codex-ide-session-buffer session)
       (codex-ide--item-detail-line
        (format "error: %s"
                (or (alist-get 'message error-info) error-info)))
       'error))
    (codex-ide--clear-item-state session item-id)
    t))

(defun codex-ide--render-restored-item-completion (session item)
  "Render restored ITEM completion for SESSION when a lazy path exists."
  (pcase (alist-get 'type item)
    ("commandExecution"
     (codex-ide--render-restored-command-completion session item))
    ("mcpToolCall"
     (codex-ide--render-restored-mcp-completion session item))
    (_ nil)))

(defun codex-ide--restored-command-start-details (session item analysis)
  "Return restored command ITEM start detail entries for SESSION.
ANALYSIS is from `codex-ide--command-analysis'.
Each entry is either (:shell COMMAND) or (:detail TEXT)."
  (let ((details nil))
    (unless (or (plist-get analysis :read-summary)
                (plist-get analysis :search-summary))
      (when-let* ((display-command (plist-get analysis :display-command))
                  ((not (string-empty-p display-command))))
        (push (list :shell display-command) details)))
    (when-let* ((cwd (alist-get 'cwd item))
                ((codex-ide--command-cwd-detail-visible-p session cwd)))
      (push (list :detail (format "cwd: %s" (abbreviate-file-name cwd)))
            details))
    (nreverse details)))

(defun codex-ide--insert-restored-command-start-block
    (session summary details)
  "Insert restored command SUMMARY and DETAILS for SESSION in one transaction."
  (let ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((restore-point (codex-ide--input-point-marker session))
               (moving (and (= (point) (point-max)) (not restore-point)))
               (active-boundary (codex-ide--active-input-boundary-marker buffer))
               (insertion-position
                (codex-ide--transcript-insertion-position buffer))
               (advance-active-boundary
                (and active-boundary
                     (= insertion-position (marker-position active-boundary))))
               (properties (codex-ide--current-agent-text-properties))
               block-range)
          (codex-ide--with-transcript-render-transaction-at
              (session buffer insertion-position)
            (codex-ide--maybe-save-transcript-position
                insertion-position
              (codex-ide-renderer-append-to-buffer
               ""
               :insertion-point insertion-position
               :restore-point restore-point
               :preserve-point t
               :move-point-to-end moving
               :after-insert
               (lambda (_start _end inserted-at)
                 (goto-char inserted-at)
                 (codex-ide-renderer-insert-output-spacing)
                 (let ((start (point)))
                   (codex-ide-renderer-insert-read-only
                    (format "* %s\n" summary)
                    'codex-ide-item-summary-face
                    properties)
                   (dolist (detail details)
                     (pcase detail
                       (`(:shell ,command)
                        ;; Restored history skips shell fontification here:
                        ;; large resumes often contain thousands of commands,
                        ;; and syntax-highlighting each historical command is
                        ;; pure display work.
                        (codex-ide-renderer-insert-read-only
                         (format "  $ %s\n" command)
                         'codex-ide-item-detail-face
                         properties))
                       (`(:detail ,text)
                        (codex-ide-renderer-insert-read-only
                         (codex-ide--item-detail-line text)
                         'codex-ide-item-detail-face
                         properties))))
                   (setq block-range (cons start (point))))
                 (codex-ide--finish-transcript-append
                  buffer
                  inserted-at
                  (cdr block-range)
                  active-boundary
                  advance-active-boundary
                  session)))))
          block-range)))))

(defun codex-ide--render-restored-command-start (session item)
  "Render restored command ITEM start for SESSION using the restore fast path."
  (let* ((buffer (codex-ide-session-buffer session))
         (item-id (alist-get 'id item))
         (item-type (alist-get 'type item))
         (command (alist-get 'command item))
         (analysis (codex-ide--command-analysis command))
         (summary (or (plist-get analysis :read-summary)
                      (plist-get analysis :search-summary)
                      "Ran command"))
         (details (codex-ide--restored-command-start-details
                   session item analysis))
         (existing-state (copy-sequence
                          (or (codex-ide--item-state session item-id) '())))
         anchor-marker)
    (when summary
      (let ((codex-ide--current-agent-item-type item-type))
        (unless (codex-ide-session-output-prefix-inserted session)
          (codex-ide--begin-turn-display session nil t))
        (codex-ide--clear-pending-output-indicator session)
        (when-let* ((range (codex-ide--insert-restored-command-start-block
                            session summary details)))
          (setq anchor-marker
                (with-current-buffer buffer
                  (copy-marker (cdr range))))
          (let ((state existing-state))
            (setq state (plist-put state :type item-type))
            (setq state (plist-put state :item item))
            (setq state (plist-put state :summary summary))
            (setq state
                  (plist-put
                   state
                   :search-request
                   (plist-get analysis :search-request)))
            (setq state (plist-put state :details-rendered t))
            (setq state (plist-put state :item-result-anchor-marker
                                   anchor-marker))
            (setq state (plist-put state :item-result-label "output"))
            (setq state (plist-put state :command-output-anchor-marker
                                   anchor-marker))
            (setq state (plist-put state :saw-output nil))
            (codex-ide--put-item-state session item-id state))
          t)))))

(defun codex-ide--replay-stored-render-item (session item)
  "Replay stored non-message ITEM into SESSION using live item render primitives."
  (let* ((item (codex-ide--normalized-stored-render-item item))
         (item-type (alist-get 'type item))
         (item-id (alist-get 'id item)))
    (when (or (member item-type '("commandExecution" "exitedReviewMode"))
              (codex-ide--summarize-item-start item))
      (when (equal item-type "fileChange")
        (codex-ide--put-current-turn-file-change session item-id item))
      (if (equal item-type "commandExecution")
          (codex-ide--render-restored-command-start session item)
        (codex-ide--render-item-start session item))
      (or (codex-ide--render-restored-item-completion session item)
          (codex-ide--render-item-completion session item))
      t)))

(defun codex-ide--replay-thread-read-turn (session turn)
  "Replay stored TURN into SESSION.
Return non-nil when any transcript content was restored."
  (let ((items (append (codex-ide--thread-read-items turn) nil))
        (turn-id (or (alist-get 'id turn) "turn"))
        (index 0)
        (restored nil))
    (with-current-buffer (codex-ide-session-buffer session)
      (let ((marker (copy-marker
                     (codex-ide--transcript-insertion-position
                      (current-buffer))
                     nil)))
        (codex-ide--record-turn-start session turn-id marker)))
    (dolist (raw-item items restored)
      (let* ((index (prog1 index
                      (setq index (1+ index))))
             (item (codex-ide--stored-item-with-id
                    raw-item
                    (format "restored-%s-item-%d" turn-id index))))
        (pcase (codex-ide--thread-read--item-kind item)
          ('user
           (setq restored
                 (or (codex-ide--append-restored-user-message
                      session
                      (codex-ide--thread-read--message-text item))
                     restored))
           (setf (codex-ide-session-output-prefix-inserted session) t
                 (codex-ide-session-current-message-item-id session) nil
                 (codex-ide-session-current-message-prefix-inserted session) nil
                 (codex-ide-session-current-message-start-marker session) nil))
          ('assistant
           (setq restored
                 (or (codex-ide--append-restored-agent-message session item)
                     restored)))
          (_
           (setq restored
                 (or (codex-ide--replay-stored-render-item session item)
                     restored))))))))

(defun codex-ide--restore-thread-read-transcript (&optional session thread-read)
  "Replay a stored transcript from THREAD-READ into SESSION.
Signal an error when THREAD-READ lacks replayable transcript items."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (unless session
    (error "No Codex session available"))
  (let* ((limit (max 0 codex-ide-resume-summary-turn-limit))
         (thread-read
          (codex-ide--thread-read-with-rollout-render-items
           thread-read
           limit))
         (turns (append (codex-ide--thread-read-turns thread-read) nil))
         (recent-turns (cond
                        ((<= limit 0) nil)
                        ((> (length turns) limit) (last turns limit))
                        (t turns)))
         (restored nil))
    (codex-ide--session-metadata-put session :turn-start-index nil)
    (codex-ide--set-pending-turn-start-marker session nil)
    (unless recent-turns
      (error "Stored thread has no replayable turns"))
    (let ((inhibit-redisplay t))
      (dolist (turn recent-turns restored)
        (setq restored
              (or (codex-ide--replay-thread-read-turn session turn)
                  restored)))
      (unless restored
        (error
         (concat
          "Stored thread transcript could not be replayed. "
          "Expected replayable userMessage/agentMessage turn items.")))
      (when restored
        (codex-ide--set-restored-thread-read session thread-read)
        (codex-ide--append-to-buffer (codex-ide-session-buffer session) "\n")
        (codex-ide--append-restored-transcript-separator
         (codex-ide-session-buffer session))))
    (setf (codex-ide-session-current-turn-id session) nil
          (codex-ide-session-current-message-item-id session) nil
          (codex-ide-session-current-message-prefix-inserted session) nil
          (codex-ide-session-current-message-start-marker session) nil
          (codex-ide-session-output-prefix-inserted session) nil
          (codex-ide-session-item-states session) (make-hash-table :test 'equal))
    (codex-ide--set-current-turn-diff-entry session nil)
    restored))

(defun codex-ide--reset-session-buffer (session)
  "Reset SESSION's transcript buffer to an empty session header."
  (let ((buffer (codex-ide-session-buffer session))
        (working-dir (codex-ide-session-directory session)))
    (with-current-buffer buffer
      (setq-local default-directory working-dir)
      (setq-local codex-ide--session session)
      (codex-ide--delete-input-overlay session)
      (codex-ide--delete-session-local-image-temp-files session)
      (codex-ide--clear-pending-local-images session)
      (setf (codex-ide-session-current-turn-id session) nil
            (codex-ide-session-current-message-item-id session) nil
            (codex-ide-session-current-message-prefix-inserted session) nil
            (codex-ide-session-current-message-start-marker session) nil
            (codex-ide-session-output-prefix-inserted session) nil
            (codex-ide-session-item-states session) (make-hash-table :test 'equal)
            (codex-ide-session-input-overlay session) nil
            (codex-ide-session-input-start-marker session) nil
            (codex-ide-session-input-prompt-start-marker session) nil
            (codex-ide-session-prompt-history-index session) nil
            (codex-ide-session-prompt-history-draft session) nil
            (codex-ide-session-interrupt-requested session) nil
            (codex-ide-session-status session) "idle")
      (dolist (key '(:active-input-boundary-marker
                     :input-display-start-marker
                     :input-end-marker
                     :running-input-list-delete-start-marker
                     :running-input-list-boundary-marker
                     :running-input-list-end-marker
                     :pending-output-indicator-text
                     :agent-message-stream-render-start-marker))
        (codex-ide--session-metadata-put session key nil))
      (let ((inhibit-read-only t))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer (point-min) :local t)
         (erase-buffer)
         (codex-ide-renderer-insert-session-header working-dir)
         (codex-ide--transcript-render-context-note-position (point))))))
  (codex-ide--session-metadata-put session :turn-start-index nil)
  (codex-ide--set-pending-turn-start-marker session nil))

(defun codex-ide--approval-decision (prompt choices)
  "Prompt the user with PROMPT and return one of CHOICES."
  (cdr (assoc (completing-read prompt choices nil t) choices)))

(defun codex-ide--unresolved-approvals-p (session)
  "Return non-nil when SESSION has unresolved approvals."
  (codex-ide-approvals-data-unresolved-p session))

(defun codex-ide--active-approval-p (session)
  "Return non-nil when SESSION has a rendered approval awaiting response."
  (> (codex-ide-approvals-data-count session :status 'active) 0))

(defun codex-ide--queued-approval-count (session)
  "Return the number of SESSION approvals waiting behind the active approval."
  (codex-ide-approvals-data-count session :status 'queued))

(defun codex-ide--approval-placeholder-text (session text)
  "Return approval placeholder TEXT annotated with SESSION queue count."
  (let ((queued (and session (codex-ide--queued-approval-count session))))
    (if (and queued (> queued 0))
        (let ((suffix (format " (%d queued)" queued)))
          (if (string-suffix-p "..." text)
              (concat (substring text 0 -3) suffix "...")
            (concat text suffix)))
      text)))

(defun codex-ide--status-preserving-unresolved-approvals (session status)
  "Return STATUS unless SESSION still needs approval attention."
  (if (and (codex-ide--unresolved-approvals-p session)
           (not (member status '("error"))))
      "approval"
    status))

(defun codex-ide--approval-display-value (value)
  "Return a compact display string for approval VALUE."
  (cond
   ((stringp value) value)
   ((symbolp value) (symbol-name value))
   (t (format "%S" value))))

(defun codex-ide--approval-result (kind value params)
  "Build the JSON-RPC result for approval KIND with VALUE and PARAMS."
  (pcase kind
    ('elicitation value)
    ('permissions
     (if (eq value 'decline)
         '((permissions . []))
       `((permissions . ,(or (alist-get 'permissions params) '()))
         (scope . ,(symbol-name value)))))
    (_
     `((decision . ,value)))))

(defun codex-ide--approval-resolution-status (kind value)
  "Return normalized approval lifecycle status for KIND resolved as VALUE."
  (pcase kind
    ('elicitation
     (pcase (alist-get 'action value)
       ("accept" 'accepted)
       ("decline" 'declined)
       ("cancel" 'canceled)
       (_ 'resolved)))
    ('permissions
     (if (eq value 'decline) 'declined 'accepted))
    (_
     (cond
      ((equal value "decline") 'declined)
      ((equal value "cancel") 'canceled)
      (t 'accepted)))))

(defun codex-ide--disable-approval-controls (start end)
  "Remove button behavior from approval decision controls between START and END."
  (let ((pos start)
        next)
    (while (< pos end)
      (setq next (or (next-single-property-change
                      pos
                      'codex-ide-approval-control
                      nil
                      end)
                     end))
      (when (get-text-property pos 'codex-ide-approval-control)
        (remove-text-properties
         pos next
         '(action nil mouse-face nil help-echo nil follow-link nil
                  keymap nil button nil category nil
                  codex-ide-approval-control nil)))
      (setq pos next))))

(defun codex-ide--mark-approval-resolved (approval label)
  "Update APPROVAL's transcript block to show resolved LABEL."
  (let* ((view (codex-ide-approvals-data-view approval))
         (buffer (marker-buffer (plist-get view :status-marker)))
         (status-marker (plist-get view :status-marker))
         (start-marker (plist-get view :start-marker))
         (end-marker (plist-get view :end-marker)))
    (when (and (buffer-live-p buffer)
               (markerp status-marker)
               (markerp start-marker)
	       (markerp end-marker))
      (with-current-buffer buffer
        (let ((session (codex-ide--session-for-buffer buffer))
              (inhibit-read-only t)
              (status-pos (marker-position status-marker))
              (block-start (marker-position start-marker))
              (block-end (marker-position end-marker)))
          (codex-ide--with-transcript-render-transaction-at
           (session buffer (or block-start status-pos))
           (when status-pos
             (save-excursion
               (goto-char status-pos)
               (codex-ide-renderer-insert-approval-resolution label)
               (when (and (markerp end-marker)
                          (eq (marker-buffer end-marker) buffer))
                 (set-marker end-marker (point)))))
           (when (and block-start block-end)
             (codex-ide--disable-approval-controls block-start block-end))
           (when (and block-start block-end)
             (codex-ide--freeze-region block-start (marker-position end-marker))
             (codex-ide--advance-active-boundary-after buffer end-marker)
             (codex-ide--transcript-render-context-note-position
              (marker-position end-marker)))))))))

(defun codex-ide--resolve-buffer-approval (session id value label)
  "Resolve active approval ID for SESSION as VALUE with display LABEL."
  (let* ((approval (codex-ide-approvals-data-get session id))
         (active-p (eq (plist-get approval :status) 'active)))
    (if (not approval)
        (message "Codex approval unknown")
      (if (not active-p)
          (message "Codex approval already resolved")
        (let* ((kind (plist-get approval :kind))
               (result (codex-ide--approval-result
                        kind
                        value
                        (plist-get approval :params)))
               (status (codex-ide--approval-resolution-status kind value)))
          (codex-ide-log-message
           session
           "%s approval resolved as %s"
           (capitalize (symbol-name kind))
           (codex-ide--approval-display-value value))
          (codex-ide--mark-approval-resolved approval label)
          (codex-ide-approvals-data-resolve
           session
           id
           status
           :decision value
           :result result
           :clear-view t)
          (codex-ide--jsonrpc-send-response session id result)
          (codex-ide--render-next-queued-approval session)
          (codex-ide--set-session-status
           session
           (codex-ide--status-preserving-unresolved-approvals
            session
            (if (codex-ide-session-current-turn-id session) "running" "idle"))
           'approval-resolved)
          (codex-ide--refresh-input-placeholder session)
          (codex-ide--update-header-line session)
          (codex-ide--sync-session-approval-minor-mode session))))))

(defun codex-ide--sync-session-approval-minor-mode (session)
  "Synchronize SESSION buffer's approval minor mode, when available."
  (when-let* ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (codex-ide-session-mode-sync-approval-minor-mode session)
        (codex-ide--sync-prompt-minor-mode session)))))

(defun codex-ide--approval-key-label (index label)
  "Return display text for approval action INDEX with LABEL."
  (format "%d - %s" index label))

(defun codex-ide--make-approval-key-action (session id label value)
  "Return a keyboard action for SESSION approval ID."
  (list :label label
        :value value
        :function
        (lambda ()
          (codex-ide--resolve-buffer-approval session id value label))))

(defun codex-ide--insert-approval-choice-button
    (session id label value &optional display-label)
  "Insert an approval button for SESSION request ID with LABEL and VALUE.

DISPLAY-LABEL, when non-nil, is used for the visible button text.  Resolution
still records LABEL."
  (codex-ide-renderer-insert-action-button
   (or display-label label)
   (lambda ()
     (codex-ide--resolve-buffer-approval session id value label))
   (format "Resolve Codex approval as %s" label)
   (codex-ide-nav-button-keymap)
   '(codex-ide-approval-control t)))

(defun codex-ide--approval-file-change-diff-text (session params)
  "Return diff text for file-change approval PARAMS in SESSION."
  (let* ((item-id (alist-get 'itemId params))
         (state (and item-id (codex-ide--item-state session item-id)))
         (streamed-diff (and state (plist-get state :diff-text))))
    (or (seq-some
         (lambda (candidate)
           (when (listp candidate)
             (let ((text (codex-ide--file-change-diff-text candidate)))
               (when (and (stringp text)
                          (not (string-empty-p text)))
                 text))))
         (list params
               (alist-get 'item params)
               (alist-get 'fileChange params)
               (alist-get 'fileChangeItem params)
               (and state (plist-get state :item))))
        (when (and (stringp streamed-diff)
                   (not (string-empty-p streamed-diff)))
          streamed-diff))))

(defun codex-ide--mark-approval-file-change-diff-rendered (session params)
  "Mark the file-change item in PARAMS as having rendered its approval diff."
  (when-let* ((item-id (alist-get 'itemId params)))
    (let ((rendered-items
           (or (codex-ide--session-metadata-get
                session
                :approval-file-change-diff-rendered-items)
               (codex-ide--session-metadata-put
                session
                :approval-file-change-diff-rendered-items
                (make-hash-table :test 'equal)))))
      (puthash item-id t rendered-items))
    (when-let* ((state (codex-ide--item-state session item-id)))
      (codex-ide--put-item-state
       session
       item-id
       (plist-put state :approval-diff-rendered t)))))

(defun codex-ide--notify-interactive-request (session message-text)
  "Notify the user that SESSION requires attention with MESSAGE-TEXT."
  (let ((buffer (codex-ide-session-buffer session)))
    (message message-text (buffer-name buffer))
    (when (codex-ide--interactive-request-display-p buffer)
      (codex-ide--show-session-buffer session :select nil))))

(cl-defun codex-ide--render-interactive-request
    (session id &key title notify-message render-body)
  "Render an inline interactive request block for SESSION request ID."
  (let ((buffer (codex-ide-session-buffer session))
        (render-state nil)
        active-boundary
        active-input-draft
        start-marker
        status-marker
        end-marker)
    (codex-ide--clear-pending-output-indicator session)
    (when (codex-ide--input-prompt-active-p session)
      (setq active-input-draft (codex-ide--current-input session))
      (codex-ide--delete-active-input-prompt session))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (restore-point (codex-ide--input-point-marker session))
            (moving (= (point) (point-max))))
        (codex-ide--ensure-output-spacing buffer)
        (setq active-boundary (codex-ide--active-input-boundary-marker buffer))
        (goto-char (codex-ide--transcript-insertion-position buffer))
        (codex-ide--with-transcript-render-transaction-at
         (session buffer (point) :local t)
         (pcase-let ((`(,start ,status ,end ,state)
                      (codex-ide-renderer-insert-interactive-request-shell
                       title
                       (lambda ()
                         (funcall render-body)))))
           (setq start-marker (copy-marker start)
                 status-marker (copy-marker status)
                 end-marker (copy-marker end)
                 render-state state)
           (set-marker
            (codex-ide-transcript-render-context-start-marker
             codex-ide--transcript-render-context)
            (marker-position start-marker))
           (codex-ide--transcript-render-context-note-position
            (marker-position end-marker)))
         (codex-ide--freeze-region (marker-position start-marker)
                                   (marker-position end-marker))
         (when (and active-boundary
                    (<= (marker-position active-boundary)
                        (marker-position start-marker)))
           (set-marker active-boundary (point)))
         (dolist (range (plist-get render-state :writable-ranges))
           (codex-ide--make-region-writable (marker-position (car range))
                                            (marker-position (cdr range))))
         (if restore-point
             (codex-ide--restore-input-point-marker restore-point)
           (when moving
             (goto-char (point-max)))))))
    (when active-input-draft
      (codex-ide--insert-input-prompt session active-input-draft))
    (codex-ide-approvals-data-activate
     session
     id
     :view (append
            (list :start-marker start-marker
                  :status-marker status-marker
                  :end-marker end-marker)
            (plist-get render-state :metadata)))
    (codex-ide--sync-session-approval-minor-mode session)
    (codex-ide--set-session-status session "approval" 'approval-requested)
    (codex-ide--refresh-input-placeholder session)
    (codex-ide--update-header-line session)
    (codex-ide--notify-interactive-request session notify-message)))

(cl-defun codex-ide--render-buffer-approval
    (session id &key title details choices params)
  "Render an inline approval block for SESSION request ID."
  (codex-ide--render-interactive-request
   session
   id
   :title title
   :notify-message "Codex approval required in %s"
   :render-body
   (lambda ()
     (let ((key-index 0)
           key-actions)
       (dolist (detail details)
         (if-let* ((diff-text (and (eq (plist-get detail :kind) 'diff)
                                   (plist-get detail :text)))
                   (item-id (alist-get 'itemId params)))
             (let ((state (copy-tree
                           (or (codex-ide--item-state session item-id) '()))))
               (codex-ide-renderer-insert-approval-label "Proposed changes:")
               (codex-ide-renderer-insert-read-only "\n\n")
               (setq state (plist-put state :item-result-anchor-marker nil))
               (codex-ide--put-item-state session item-id state)
               (codex-ide--insert-approval-file-change-diff-widget
                session item-id diff-text)
               (codex-ide-renderer-insert-read-only "\n"))
           (codex-ide-renderer-insert-approval-detail detail))
         (unless (eq (plist-get detail :kind) 'diff)
           (codex-ide-renderer-insert-read-only "\n")))
       (dolist (choice choices)
         (setq key-index (1+ key-index))
         (let ((label (car choice))
               (value (cdr choice)))
           (push (codex-ide--make-approval-key-action session id label value)
                 key-actions)
           (codex-ide--insert-approval-choice-button
            session
            id
            label
            value
            (codex-ide--approval-key-label key-index label)))
         (codex-ide-renderer-insert-read-only "\n"))
       (codex-ide-renderer-insert-read-only "\n")
       (list :metadata (list :key-actions (nreverse key-actions)))))))

(defun codex-ide--schedule-interactive-request (session body on-quit on-error)
  "Run BODY for SESSION on the next tick with shared quit/error handling."
  (run-at-time
   0 nil
   (lambda ()
     (condition-case err
         (funcall body)
       (quit
        (funcall on-quit))
       (error
        (funcall on-error err))))))

(defun codex-ide--elicitation-choice-options (field)
  "Return button options for elicitation FIELD."
  (pcase (plist-get field :type)
    ("boolean"
     (append
      '(("true" . t)
        ("false" . :json-false))
      (unless (plist-get field :requiredp)
        '(("skip" . :codex-ide-mcp-elicitation-omit)))))
    (_
     (let ((choices nil)
           (values (plist-get field :enum))
           (names (plist-get field :enum-names)))
       (cl-mapc
        (lambda (value label)
          (push (cons (or label (format "%s" value)) value) choices))
        values
        (append names (make-list (max 0 (- (length values) (length names))) nil)))
       (setq choices (nreverse choices))
       (unless (plist-get field :requiredp)
         (setq choices (append choices '(("skip" . :codex-ide-mcp-elicitation-omit)))))
       choices))))

(defun codex-ide--elicitation-choice-label (field value)
  "Return a display label for elicitation FIELD VALUE."
  (cond
   ((or (null value)
        (eq value :codex-ide-mcp-elicitation-omit))
    (if (plist-get field :requiredp) "<unset>" "skip"))
   ((equal (plist-get field :type) "boolean")
    (if (eq value t) "true" "false"))
   (t
    (or (car (rassoc value (codex-ide--elicitation-choice-options field)))
        (format "%s" value)))))

(defun codex-ide--set-elicitation-choice-display (field label)
  "Replace FIELD's current choice display text with LABEL."
  (let ((start-marker (plist-get field :display-start-marker))
        (end-marker (plist-get field :display-end-marker)))
    (when (and (markerp start-marker)
               (markerp end-marker)
               (marker-buffer start-marker))
      (let ((buffer (marker-buffer start-marker)))
        (with-current-buffer buffer
          (let ((inhibit-read-only t)
                (session (codex-ide--session-for-buffer buffer)))
            (codex-ide--with-transcript-render-transaction-at
             (session buffer (marker-position start-marker) :local t)
             (save-excursion
               (codex-ide-renderer-replace-marker-region
                start-marker end-marker label))
             (codex-ide--transcript-render-context-note-position
              (marker-position end-marker)))))))))

(defun codex-ide--set-elicitation-choice-value (_session _id field label value)
  "Set FIELD for SESSION elicitation ID to VALUE and display LABEL."
  (setcar (plist-get field :value-cell) value)
  (codex-ide--set-elicitation-choice-display field label))

(defun codex-ide--elicitation-field-raw-value (field)
  "Return the current raw value for elicitation FIELD."
  (pcase (plist-get field :input-kind)
    ('choice (car (plist-get field :value-cell)))
    (_
     (let* ((start (marker-position (plist-get field :start-marker)))
            (end (marker-position (plist-get field :end-marker)))
            (text (buffer-substring-no-properties start end)))
       (string-remove-suffix "\n" text)))))

(defun codex-ide--submit-buffer-elicitation (session id)
  "Validate and submit elicitation response for SESSION request ID."
  (let* ((approval (codex-ide-approvals-data-get session id))
         (fields (codex-ide-approvals-data-view-get approval :fields))
         (content nil))
    (unless (and approval (eq (plist-get approval :status) 'active))
      (user-error "Codex elicitation already resolved"))
    (condition-case err
        (progn
          (dolist (field fields)
            (let ((value (codex-ide-mcp-elicitation-parse-field-value
                          field
                          (with-current-buffer (codex-ide-session-buffer session)
                            (codex-ide--elicitation-field-raw-value field)))))
              (unless (eq value :codex-ide-mcp-elicitation-omit)
                (push (cons (plist-get field :name) value) content))))
          (codex-ide--resolve-buffer-approval
           session
           id
           `((action . "accept")
             (content . ,(nreverse content)))
           "submit"))
      (error
       (message "Codex elicitation error: %s" (error-message-string err))))))

(defun codex-ide--insert-elicitation-field (session id field writable-ranges)
  "Insert one elicitation FIELD and return updated state."
  (let* ((choices (codex-ide--elicitation-choice-options field))
         (default (plist-get field :default))
         (choice-field-p (or (plist-get field :enum)
                             (equal (plist-get field :type) "boolean")))
         (initial (if (or (member default (mapcar #'cdr choices))
                          (and (null default)
                               (not (plist-get field :requiredp))))
                      default
                    nil))
         (value-cell (and choice-field-p (list initial)))
         rendered-field)
    (let ((result
           (codex-ide-renderer-insert-elicitation-field
            (codex-ide-mcp-elicitation-format-field-prompt field)
            (if choice-field-p 'choice 'text)
            (if choice-field-p
                (codex-ide--elicitation-choice-label field initial)
              (plist-get field :default))
            choices
            writable-ranges
            (lambda (label value)
              (codex-ide--set-elicitation-choice-value
               session id rendered-field label value))
            (codex-ide-nav-button-keymap))))
      (setq rendered-field
            (append field
                    (if choice-field-p
                        (list :input-kind 'choice
                              :value-cell value-cell
                              :display-start-marker
                              (plist-get result :display-start-marker)
                              :display-end-marker
                              (plist-get result :display-end-marker))
                      (list :input-kind 'text
                            :start-marker (plist-get result :start-marker)
                            :end-marker (plist-get result :end-marker)))))
      (list rendered-field
            (plist-get result :writable-ranges)))))

(defun codex-ide--render-buffer-elicitation (session id params)
  "Render PARAMS as an inline elicitation block for SESSION request ID."
  (let* ((request (codex-ide-mcp-elicitation-normalize-request params))
         (mode (or (alist-get 'mode request) "form"))
         (message (string-trim (or (alist-get 'message request) "")))
         (schema (alist-get 'requestedSchema request))
         (fields (and schema
                      (codex-ide-mcp-elicitation-field-specs schema)))
         (writable-ranges nil)
         rendered-fields)
    (codex-ide--render-interactive-request
     session
     id
     :title "[Input required]"
     :notify-message "Codex input required in %s"
     :render-body
     (lambda ()
       (codex-ide-renderer-insert-approval-label "Request: ")
       (codex-ide-renderer-insert-read-only
        (concat (codex-ide-mcp-elicitation-format-request request) "\n"))
       (unless (string-empty-p message)
         (codex-ide-renderer-insert-approval-label "Message: ")
         (codex-ide-renderer-insert-read-only (concat message "\n")))
       (when-let* ((url (alist-get 'url request)))
         (codex-ide-renderer-insert-approval-label "URL: ")
         (codex-ide-renderer-insert-read-only (concat url "\n")))
       (codex-ide-renderer-insert-read-only "\n")
       (dolist (field fields)
         (pcase-let ((`(,rendered-field ,new-ranges)
                      (codex-ide--insert-elicitation-field
                       session id field writable-ranges)))
           (push rendered-field rendered-fields)
           (setq writable-ranges new-ranges)))
       (setq rendered-fields (nreverse rendered-fields))
       (pcase mode
         ("url"
          (codex-ide-renderer-insert-action-button
           "open and continue"
           (lambda ()
             (browse-url (alist-get 'url request))
             (codex-ide--resolve-buffer-approval
              session id '((action . "accept")) "open and continue"))
           nil
           (codex-ide-nav-button-keymap)
           '(codex-ide-approval-control t))
          (codex-ide-renderer-insert-read-only "\n")
          (codex-ide-renderer-insert-action-button
           "continue"
           (lambda ()
             (codex-ide--resolve-buffer-approval
              session id '((action . "accept")) "continue"))
           nil
           (codex-ide-nav-button-keymap)
           '(codex-ide-approval-control t))
          (codex-ide-renderer-insert-read-only "\n"))
         (_
          (codex-ide-renderer-insert-action-button
           "submit"
           (lambda ()
             (codex-ide--submit-buffer-elicitation session id))
           nil
           (codex-ide-nav-button-keymap)
           '(codex-ide-approval-control t))
          (codex-ide-renderer-insert-read-only "\n")))
       (codex-ide-renderer-insert-action-button
        "decline"
        (lambda ()
          (codex-ide--resolve-buffer-approval
           session id '((action . "decline")) "decline"))
        nil
        (codex-ide-nav-button-keymap)
        '(codex-ide-approval-control t))
       (codex-ide-renderer-insert-read-only "\n")
       (codex-ide-renderer-insert-action-button
        "cancel"
        (lambda ()
          (codex-ide--resolve-buffer-approval
           session id '((action . "cancel")) "cancel"))
        nil
        (codex-ide-nav-button-keymap)
        '(codex-ide-approval-control t))
       (codex-ide-renderer-insert-read-only "\n\n")
       (list :writable-ranges writable-ranges
             :metadata (list :fields rendered-fields))))))

(defun codex-ide--command-approval-choices (params)
  "Build completion choices for a command approval request from PARAMS."
  (let ((amendment (alist-get 'proposedExecpolicyAmendment params)))
    (append
     '(("accept" . "accept")
       ("accept for session" . "acceptForSession"))
     (when amendment
       `((,(format "accept and allow prefix (%s)"
                   (mapconcat #'identity amendment " "))
          . ,`((acceptWithExecpolicyAmendment
                . ((execpolicy_amendment . ,amendment)))))))
     '(("decline" . "decline")
       ("cancel turn" . "cancel")))))

(defun codex-ide--enqueue-interactive-request (session id kind params)
  "Queue approval-like request ID of KIND with PARAMS for SESSION."
  (codex-ide-approvals-data-add
   session
   id
   kind
   params
   :status 'queued
   :turn-id (codex-ide-session-current-turn-id session))
  (codex-ide--set-session-status session "approval" 'approval-requested)
  (codex-ide--refresh-input-placeholder session)
  (codex-ide--update-header-line session)
  (codex-ide--run-session-event
   'approval-requested
   session
   :id id
   :kind kind
   :params params)
  (unless (codex-ide--active-approval-p session)
    (codex-ide--render-next-queued-approval session)))

(defun codex-ide--render-command-approval (session approval)
  "Render queued command APPROVAL for SESSION."
  (let* ((id (plist-get approval :id))
         (params (plist-get approval :params))
         (command (codex-ide--display-command-string
                   (or (alist-get 'command params) "unknown command")))
         (choices (codex-ide--command-approval-choices params)))
    (codex-ide--render-buffer-approval
     session
     id
     :title "[Approval required]"
     :details (delq nil
                    (list
                     (list :kind 'command :text command)
                     (when-let* ((reason (alist-get 'reason params)))
                       (list :label "Reason" :text reason))))
     :choices choices
     :params params)))

(defun codex-ide--render-file-change-approval (session approval)
  "Render queued file-change APPROVAL for SESSION."
  (let* ((id (plist-get approval :id))
         (params (plist-get approval :params))
         (reason (or (alist-get 'reason params) "approve file changes"))
         (choices '(("accept" . "accept")
                    ("accept for session" . "acceptForSession")
                    ("decline" . "decline")
                    ("cancel turn" . "cancel"))))
    (codex-ide--render-buffer-approval
     session
     id
     :title "[Approval required]"
     :details (delq nil
                    (list
                     (list :label "Approve file changes" :text reason)
                     (when-let* ((diff-text
                                  (codex-ide--approval-file-change-diff-text
                                   session
                                   params)))
                       (codex-ide--mark-approval-file-change-diff-rendered
                        session
                        params)
                       (list :kind 'diff :text diff-text))))
     :choices choices
     :params params)))

(defun codex-ide--render-permissions-approval (session approval)
  "Render queued permissions APPROVAL for SESSION."
  (let* ((id (plist-get approval :id))
         (params (plist-get approval :params))
         (permissions (or (alist-get 'permissions params) '()))
         (choices '(("grant for turn" . turn)
                    ("grant for session" . session)
                    ("decline" . decline))))
    (codex-ide--render-buffer-approval
     session
     id
     :title "[Approval required]"
     :details (append
               (when-let* ((reason (alist-get 'reason params)))
                 (list (list :label "Reason" :text reason)))
               (when permissions
                 (list (list :label "Permissions"
                             :text (format "%S" permissions)))))
     :choices choices
     :params params)))

(defun codex-ide--render-approval-record (session approval)
  "Render queued APPROVAL for SESSION."
  (pcase (plist-get approval :kind)
    ('command
     (codex-ide--render-command-approval session approval))
    ('file-change
     (codex-ide--render-file-change-approval session approval))
    ('permissions
     (codex-ide--render-permissions-approval session approval))
    ('elicitation
     (codex-ide--render-buffer-elicitation
      session
      (plist-get approval :id)
      (plist-get approval :params)))
    (kind
     (error "Unsupported approval kind: %S" kind))))

(defun codex-ide--send-approval-render-failure (session approval err)
  "Resolve APPROVAL after render ERR prevents showing it."
  (let ((id (plist-get approval :id))
        (kind (plist-get approval :kind)))
    (codex-ide-log-message
     session
     "%s approval render failed: %s"
     (capitalize (symbol-name kind))
     (error-message-string err))
    (pcase kind
      ('permissions
       (codex-ide--jsonrpc-send-response session id '((permissions . []))))
      ('elicitation
       (codex-ide--jsonrpc-send-error session id -32603
                                      (error-message-string err)))
      (_
       (codex-ide--jsonrpc-send-response session id '((decision . "cancel")))))
    (codex-ide-approvals-data-resolve
     session
     id
     'canceled
     :decision 'render-failed
     :result nil
     :clear-view t)))

(defun codex-ide--render-next-queued-approval (session)
  "Render SESSION's oldest queued approval, if any."
  (when-let* ((approval (car (codex-ide-approvals-data-queued-list session))))
    (condition-case err
        (codex-ide--render-approval-record session approval)
      (error
       (codex-ide--send-approval-render-failure session approval err)
       (codex-ide--render-next-queued-approval session)))
    t))

(defun codex-ide--handle-command-approval (&optional session id params)
  "Handle a command approval request for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (codex-ide--schedule-interactive-request
   session
   (lambda ()
     (codex-ide--enqueue-interactive-request session id 'command params))
   (lambda ()
     (codex-ide-log-message session "Command approval prompt quit; canceling turn")
     (codex-ide--jsonrpc-send-response session id '((decision . "cancel"))))
   (lambda (err)
     (codex-ide-log-message
      session
      "Command approval failed: %s"
      (error-message-string err))
     (codex-ide--jsonrpc-send-response session id '((decision . "cancel"))))))

(defun codex-ide--handle-file-change-approval (&optional session id params)
  "Handle a file-change approval request for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (codex-ide--schedule-interactive-request
   session
   (lambda ()
     (codex-ide--enqueue-interactive-request session id 'file-change params))
   (lambda ()
     (codex-ide-log-message session "File-change approval prompt quit; canceling turn")
     (codex-ide--jsonrpc-send-response session id '((decision . "cancel"))))
   (lambda (err)
     (codex-ide-log-message
      session
      "File-change approval failed: %s"
      (error-message-string err))
     (codex-ide--jsonrpc-send-response session id '((decision . "cancel"))))))

(defun codex-ide--handle-permissions-approval (&optional session id params)
  "Handle a permissions approval request for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (codex-ide--schedule-interactive-request
   session
   (lambda ()
     (codex-ide--enqueue-interactive-request session id 'permissions params))
   (lambda ()
     (codex-ide-log-message session "Permissions approval prompt quit; declining")
     (codex-ide--jsonrpc-send-response session id '((permissions . []))))
   (lambda (err)
     (codex-ide-log-message
      session
      "Permissions approval failed: %s"
      (error-message-string err))
     (codex-ide--jsonrpc-send-response session id '((permissions . []))))))

(defun codex-ide--handle-elicitation-request (&optional session id params)
  "Handle an MCP elicitation request for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (codex-ide--schedule-interactive-request
   session
   (lambda ()
     (if (and (fboundp 'codex-ide-mcp-bridge-request-exempt-from-approval-p)
              (codex-ide-mcp-bridge-request-exempt-from-approval-p params))
	 (let ((result '((action . "accept"))))
           (codex-ide-log-message
            session
            "Elicitation request resolved as %s"
            (alist-get 'action result))
           (codex-ide--jsonrpc-send-response session id result))
       (codex-ide--enqueue-interactive-request session id 'elicitation params)))
   (lambda ()
     (codex-ide-log-message session "Elicitation request quit; canceling")
     (codex-ide--jsonrpc-send-response session id '((action . "cancel"))))
   (lambda (err)
     (codex-ide-log-message
      session
      "Elicitation request failed: %s"
      (error-message-string err))
     (codex-ide--jsonrpc-send-error session id -32603
                                    (error-message-string err)))))

(defun codex-ide--handle-server-request (&optional session message)
  "Handle a server-initiated request MESSAGE for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((id (alist-get 'id message))
        (method (alist-get 'method message))
        (params (alist-get 'params message)))
    (codex-ide-log-message session "Received server request %s (id=%s)" method id)
    (pcase method
      ((or "elicitation/create"
           "mcpServer/elicitation/request")
       (codex-ide--handle-elicitation-request session id params))
      ("item/commandExecution/requestApproval"
       (codex-ide--handle-command-approval session id params))
      ("item/fileChange/requestApproval"
       (codex-ide--handle-file-change-approval session id params))
      ("item/permissions/requestApproval"
       (codex-ide--handle-permissions-approval session id params))
      (_
       (codex-ide-log-message session "Unsupported server request %s" method)
       (codex-ide--append-to-buffer
        (codex-ide-session-buffer session)
        (format "\n[Codex requested unsupported method %s]\n" method)
        'warning)
       (codex-ide--jsonrpc-send-error session id -32601
                                      (format "Unsupported method: %s" method))))))

(defun codex-ide--append-notification-additional-details (session details)
  "Append notification DETAILS to SESSION."
  (when details
    (codex-ide--append-to-buffer
     (codex-ide-session-buffer session)
     (concat "\n"
             (mapconcat (lambda (detail) (format "  └ %s" detail)) details "\n")
             "\n")
     'shadow)))

(defun codex-ide--handle-retryable-notification-error (session info)
  "Render a retry notice from INFO for SESSION."
  (let* ((message (or (alist-get 'message info) "Retrying"))
         (notice (format "[Codex retrying] %s" message))
         (details (codex-ide--notification-error-additional-details info)))
    (codex-ide-log-message session "Retryable Codex error: %s" message)
    (unless (equal notice (codex-ide--session-metadata-get session :last-retry-notice))
      (codex-ide--session-metadata-put session :last-retry-notice notice)
      (codex-ide--append-to-buffer
       (codex-ide-session-buffer session)
       (concat "\n" notice "\n"
               (mapconcat (lambda (detail) (format "  └ %s" detail)) details "\n")
               "\n")
       'shadow))))

(defun codex-ide--notification-belongs-to-session-p (session params)
  "Return non-nil when notification PARAMS should mutate SESSION.
Notifications without a `threadId' are treated as session-scoped for backward
compatibility with older app-server payloads and global notifications."
  (let ((notification-thread-id (alist-get 'threadId params))
        (session-thread-id (codex-ide-session-thread-id session)))
    (or (null notification-thread-id)
        (null session-thread-id)
        (equal notification-thread-id session-thread-id))))

(defun codex-ide--handle-notification (&optional session message)
  "Handle a notification MESSAGE for SESSION."
  (setq session (or session (codex-ide--get-default-session-for-current-buffer)))
  (let ((method (alist-get 'method message))
        (params (alist-get 'params message))
        (buffer (codex-ide-session-buffer session)))
    (codex-ide-log-message session "Received notification %s" method)
    (if (not (codex-ide--notification-belongs-to-session-p session params))
        (codex-ide-log-message
         session
         "Ignoring notification %s for thread %s (session thread %s)"
         method
         (alist-get 'threadId params)
         (codex-ide-session-thread-id session))
      (pcase method
	("thread/started"
	 (codex-ide--remember-reasoning-effort session params)
	 (codex-ide--remember-model-name session params)
	 (when-let* ((thread-id (alist-get 'id (alist-get 'thread params))))
	   (setf (codex-ide-session-thread-id session) thread-id)
	   (codex-ide--mark-session-thread-attached session)
	   (codex-ide--run-session-event
	    'thread-attached
	    session
	    :thread-id thread-id
	    :action "Started"))
	 (codex-ide-log-message
	  session
	  "Thread started: %s"
	  (codex-ide-session-thread-id session))
	 (codex-ide--set-session-status session "idle" 'thread-started)
	 (codex-ide--update-header-line session))
	("thread/settings/updated"
	 (codex-ide--remember-reasoning-effort session params)
	 (codex-ide--remember-model-name session params)
	 (codex-ide--check-reported-turn-config
          session
          "thread/settings/updated"
          params)
	 (codex-ide-log-message
	  session
	  "Thread settings updated: model=%s effort=%s"
	  (codex-ide--server-model-name session)
	  (codex-ide--session-metadata-get session :reasoning-effort))
	 (codex-ide--update-header-line session))
	("thread/status/changed"
	 (let* ((thread (alist-get 'thread params))
	        (status (or (alist-get 'status params)
	                    (alist-get 'status thread)))
	        (normalized-status (codex-ide--normalize-session-status status)))
           (when normalized-status
             (codex-ide--set-session-status
              session
              (codex-ide--status-preserving-unresolved-approvals
               session
               normalized-status)
              'thread-status-changed)
             (codex-ide--sync-pending-output-indicator-for-status
              session
              (codex-ide-session-status session))))
	 (codex-ide-log-message
          session
          "Thread status changed to %s"
          (codex-ide-session-status session))
	 (codex-ide--update-header-line session))
	("thread/tokenUsage/updated"
	 (let ((token-usage (alist-get 'tokenUsage params)))
           (codex-ide--session-metadata-put session :token-usage token-usage)
	   (codex-ide-log-message
	    session
	    "Token usage updated: total=%s window=%s"
	    (alist-get 'totalTokens (alist-get 'total token-usage))
	    (alist-get 'modelContextWindow token-usage))
	   (codex-ide--update-header-line session)
	   (codex-ide--schedule-live-usage-refresh session)
           (codex-ide-usage-note-updated session 'context)))
	("account/rateLimits/updated"
	 (let ((rate-limits (alist-get 'rateLimits params)))
	   (codex-ide--session-metadata-put session :rate-limits rate-limits)
	   (codex-ide-log-message
	    session
	    "Rate limits updated: used=%s%% plan=%s"
	    (alist-get 'usedPercent (alist-get 'primary rate-limits))
	    (or (alist-get 'planType rate-limits) "unknown"))
	   (codex-ide--update-header-line session)
	   (codex-ide--schedule-live-usage-refresh session)
           (codex-ide-usage-note-updated session 'quota)))
        ("skills/changed"
         (codex-ide-log-message
          session
          "Skills changed; refreshing skill completion cache")
         (codex-ide-mention-refresh-skill-cache-after-change session))
	("turn/started"
	 (codex-ide--remember-reasoning-effort session params)
	 (codex-ide--remember-or-request-model-name session params)
	 (codex-ide--check-reported-turn-config
          session
          "turn/started"
          params)
	 (let ((turn-id (or (alist-get 'id (alist-get 'turn params))
                            (alist-get 'turnId params))))
           (setf (codex-ide-session-current-turn-id session) turn-id
		 (codex-ide-session-current-message-item-id session) nil
		 (codex-ide-session-current-message-prefix-inserted session) nil
		 (codex-ide-session-current-message-start-marker session) nil
		 (codex-ide-session-item-states session) (make-hash-table :test 'equal))
           (codex-ide--record-pending-turn-start session turn-id)
           (codex-ide--mark-current-turn-diff-started session turn-id)
           (codex-ide-session-diff-note-session-updated session))
	 (codex-ide--set-session-status session "running" 'turn-started)
	 (codex-ide--session-metadata-put
          session
          :approval-file-change-diff-rendered-items
          nil)
	 (codex-ide-log-message
          session
          "Turn started: %s"
          (codex-ide-session-current-turn-id session))
	 (codex-ide--run-session-event
          'turn-started
          session
          :turn-id (codex-ide-session-current-turn-id session))
	 (codex-ide--update-header-line session)
	 (unless (codex-ide-session-output-prefix-inserted session)
           ;; Local prompt submissions prepare the transcript before sending
           ;; turn/start. A review can start while the editable prompt is a draft.
           (if (codex-ide--input-prompt-active-p session)
               (with-current-buffer buffer
                 (codex-ide--record-turn-start
                  session
                  (codex-ide-session-current-turn-id session)
                  (copy-marker (codex-ide--transcript-insertion-position buffer)))
                 (setf (codex-ide-session-output-prefix-inserted session) t)
                 (codex-ide--insert-pending-output-indicator session))
             (codex-ide--begin-turn-display session))))
	("item/started"
	 (when-let* ((item (alist-get 'item params)))
           (when (codex-ide--item-reports-turn-config-p item)
             (when (codex-ide--remember-or-request-model-name session item)
               (codex-ide--update-header-line session))
             (codex-ide--check-reported-turn-config
              session
              "item/started"
              item))
           (codex-ide-log-message
            session
            "Item started: %s (%s)"
            (alist-get 'id item)
            (alist-get 'type item))
           (when (equal (alist-get 'type item) "fileChange")
             (codex-ide--put-current-turn-file-change
              session
              (alist-get 'id item)
              item)
             (codex-ide-session-diff-note-session-updated session))
           (codex-ide--render-item-start session item)))
	("item/agentMessage/delta"
	 (let ((item-id (alist-get 'itemId params))
               (delta (or (alist-get 'delta params) "")))
           (let ((codex-ide--current-agent-item-type "agentMessage"))
             (when (and codex-ide-log-stream-deltas
			(not (string-empty-p delta)))
               (codex-ide-log-message
		session
		"Agent delta for item %s (%d chars)"
		item-id
		(length delta)))
             (codex-ide--ensure-agent-message-prefix session item-id)
             (codex-ide--append-agent-text buffer delta)
             (when codex-ide-renderer-render-markdown-during-streaming
               (codex-ide--render-current-agent-message-markdown-streaming
		session
		item-id)))))
	("item/commandExecution/outputDelta"
	 (let ((item-id (alist-get 'itemId params))
               (delta (or (alist-get 'delta params) "")))
           (when codex-ide-log-stream-deltas
             (codex-ide-log-message
              session
              "Command output delta for item %s (%d chars)"
              item-id
              (length delta)))
           (unless (string-empty-p delta)
             (let ((state (codex-ide--store-command-output-delta
                           session
                           item-id
                           delta)))
               (if (or (plist-get state :summary)
                       (plist-get state :command-output-overlay))
                   (codex-ide--render-command-output-state session item-id)
		 (codex-ide--put-item-state
                  session
                  item-id
                  (plist-put
                   state
                   :pending-output-p
                   t)))))))
	("item/fileChange/outputDelta"
	 (let ((item-id (alist-get 'itemId params))
               (delta (or (alist-get 'delta params) "")))
           (when codex-ide-log-stream-deltas
             (codex-ide-log-message
              session
              "File-change delta for item %s (%d chars)"
              item-id
              (length delta)))
           (when-let* ((state (codex-ide--item-state session item-id)))
             (codex-ide--put-item-state
              session
              item-id
              (plist-put state :diff-text
			 (concat (or (plist-get state :diff-text) "") delta))))
           (unless (string-empty-p delta)
             (codex-ide--put-current-turn-file-change session item-id nil delta)
             (codex-ide-session-diff-note-session-updated session))))
	("item/plan/delta"
	 (when codex-ide-log-stream-deltas
           (codex-ide-log-message
            session
            "Plan delta (%d chars)"
            (length (or (alist-get 'delta params) ""))))
	 (codex-ide--render-plan-delta session params))
	("item/reasoning/summaryTextDelta"
	 (when codex-ide-log-stream-deltas
           (codex-ide-log-message
            session
            "Reasoning summary delta (%d chars)"
            (length (or (alist-get 'delta params)
			(alist-get 'text params)
			""))))
	 (codex-ide--render-reasoning-delta session params))
	("item/completed"
	 (when-let* ((item (alist-get 'item params)))
           (when (codex-ide--item-reports-turn-config-p item)
             (when (codex-ide--remember-or-request-model-name session item)
               (codex-ide--update-header-line session))
             (codex-ide--check-reported-turn-config
              session
              "item/completed"
              item))
           (codex-ide-log-message
            session
            "Item completed: %s (%s, status=%s)"
            (alist-get 'id item)
            (alist-get 'type item)
            (alist-get 'status item))
           (when (equal (alist-get 'type item) "fileChange")
             (codex-ide--put-current-turn-file-change
              session
              (alist-get 'id item)
              item)
             (codex-ide-session-diff-note-session-updated session))
           (codex-ide--render-item-completion session item)))
	("turn/completed"
	 (let ((interrupted (codex-ide-session-interrupt-requested session))
               (turn-id (codex-ide-session-current-turn-id session)))
           (codex-ide-log-message
            session
            "Turn completed: %s"
            turn-id)
           (if turn-id
               (progn
		 (codex-ide--mark-current-turn-diff-completed session)
		 (codex-ide-session-diff-note-session-updated session)
		 (when interrupted
                   (codex-ide-log-message session "Turn completed after interrupt request"))
		 (codex-ide--finish-turn
                  session
                  (when interrupted "[Agent interrupted]"))
		 (codex-ide--maybe-submit-queued-prompt session))
             (codex-ide-log-message
              session
              "Ignoring duplicate turn/completed notification for an already-closed turn"))))
	("error"
	 (let* ((codex-ide--current-agent-item-type "error")
		(info (codex-ide--notification-error-info params))
		(message (codex-ide--notification-error-message info))
		(details (codex-ide--notification-error-additional-details info))
		(detail (codex-ide--notification-error-display-detail info))
		(classification
		 (codex-ide--classify-session-error
                  detail
                  (alist-get 'http-status info))))
           (codex-ide-log-message session "Error notification: %S" params)
           (if (alist-get 'will-retry info)
               (codex-ide--handle-retryable-notification-error session info)
             (progn
               (codex-ide--render-session-error
		session
		(list message (alist-get 'http-status info))
		"Codex notification")
               (codex-ide--append-notification-additional-details session details)
               (codex-ide--recover-from-session-error session classification)))))
	((or "notifications/elicitation/complete"
             "mcpServer/elicitation/complete")
	 (codex-ide-log-message
          session
          "Elicitation completed: %s"
          (alist-get 'elicitationId params))
	 (codex-ide--append-to-buffer
          buffer
          (format "\n[%s]\n"
                  (codex-ide-mcp-elicitation-format-completion params))
          'shadow))
        (_ nil)))))

(defun codex-ide--queued-prompts (session)
  "Return SESSION's queued prompt entries."
  (or (codex-ide--session-metadata-get session :queued-prompts)
      '()))

(defun codex-ide--set-queued-prompts (session prompts)
  "Set SESSION's queued prompt entries to PROMPTS."
  (codex-ide--session-metadata-put session :queued-prompts prompts))

(defun codex-ide--queued-prompt-p (session)
  "Return non-nil when SESSION has at least one queued prompt."
  (consp (codex-ide--queued-prompts session)))

(defun codex-ide--queued-prompt-entry
    (prompt payload &optional local-images)
  "Return a queued prompt entry for PROMPT, PAYLOAD, and image metadata."
  (list :prompt prompt
        :payload payload
        :local-images local-images))

(defun codex-ide--clear-queued-prompts (session)
  "Clear SESSION's queued prompt metadata."
  (codex-ide--set-queued-prompts session nil)
  (codex-ide--session-metadata-put session :queued-prompt nil)
  (codex-ide--session-metadata-put session :queued-prompt-payload nil)
  (codex-ide--session-metadata-put session :queued-prompt-start-marker nil))

(defun codex-ide--prompt-for-submission (session prompt)
  "Return prompt text for SESSION using explicit PROMPT or the active input."
  (or prompt
      (if (eq (current-buffer) (codex-ide-session-buffer session))
          (codex-ide-mention-preserve-literal-text
           (codex-ide--current-input session) session)
        (read-string "Codex prompt: "))))

(defun codex-ide--submission-origin-buffer (session)
  "Return the buffer from which a prompt submission originated for SESSION."
  (or codex-ide--prompt-origin-buffer
      (and (eq (current-buffer) (codex-ide-session-buffer session))
           (codex-ide-session-buffer session))
      (current-buffer)))

(defun codex-ide--ensure-busy-session-submission-origin (session)
  "Signal if SESSION is busy and submission did not originate in its buffer."
  (when (codex-ide-session-current-turn-id session)
    (let ((origin-buffer (codex-ide--submission-origin-buffer session))
          (session-buffer (codex-ide-session-buffer session)))
      (unless (eq origin-buffer session-buffer)
        (user-error
         "Codex session is busy in %s; switch to that session buffer to send steering input, or wait for the turn to finish"
         (if (buffer-live-p session-buffer)
             (buffer-name session-buffer)
           "its session buffer"))))))

(defun codex-ide--turn-start-params (session thread-id payload)
  "Build `turn/start` params for SESSION THREAD-ID using PAYLOAD."
  `((threadId . ,thread-id)
    ,@(when-let* ((approval-policy
                   (codex-ide-config-effective-value 'approval-policy session)))
        `((approvalPolicy . ,approval-policy)))
    ,@(when-let* ((sandbox-policy
                   (codex-ide--turn-start-sandbox-policy session)))
        `((sandboxPolicy . ,sandbox-policy)))
    ,@(when-let* ((model (codex-ide-config-effective-value 'model session)))
        `((model . ,model)))
    ,@(when-let* ((service-tier
                   (codex-ide--fast-service-tier session)))
        `((serviceTier . ,service-tier)))
    (effort . ,(codex-ide-config-effective-reasoning-effort session))
    ,@(when-let* ((personality
                   (codex-ide-config-effective-value 'personality session)))
        `((personality . ,personality)))
    (input . ,(alist-get 'input payload))))

(defun codex-ide--turn-config-snapshot (params)
  "Return the config-related subset of `turn/start` PARAMS."
  (delq nil
        (mapcar (lambda (key)
                  (when-let* ((value (alist-get key params)))
                    (cons key value)))
                '(approvalPolicy
                  sandboxPolicy
                  model
                  serviceTier
                  effort
                  personality))))

(defun codex-ide--nested-reported-config-value (payload key)
  "Return KEY from PAYLOAD or one of app-server's nested config containers."
  (let* ((thread (and (listp payload) (alist-get 'thread payload)))
         (turn (and (listp payload) (alist-get 'turn payload)))
         (item (and (listp payload) (alist-get 'item payload)))
         (result (and (listp payload) (alist-get 'result payload)))
         (thread-settings (and (listp payload)
                               (alist-get 'threadSettings payload)))
         (root (and (listp payload)
                    (or (alist-get 'config payload)
                        (alist-get 'effectiveConfig payload))))
         (settings (and (listp root)
                        (or (alist-get 'settings root)
                            (alist-get 'config root)))))
    (seq-find
     (lambda (value)
       (not (null value)))
     (list (and (listp payload) (alist-get key payload))
           (and (listp thread) (alist-get key thread))
           (and (listp turn) (alist-get key turn))
           (and (listp item) (alist-get key item))
           (and (listp result) (alist-get key result))
           (and (listp thread-settings) (alist-get key thread-settings))
           (and (listp root) (alist-get key root))
           (and (listp settings) (alist-get key settings))))))

(defun codex-ide--reported-turn-config (payload)
  "Extract config settings reported by app-server PAYLOAD."
  (delq nil
        (list
         (when-let* ((model (codex-ide--extract-model-name payload)))
           (cons 'model model))
         (when-let* ((service-tier
                      (codex-ide--nested-reported-config-value
                       payload
                       'serviceTier)))
           (cons 'serviceTier service-tier))
         (when-let* ((effort (codex-ide--extract-reasoning-effort payload)))
           (cons 'effort effort))
         (when-let* ((approval-policy
                      (codex-ide--nested-reported-config-value
                       payload
                       'approvalPolicy)))
           (cons 'approvalPolicy approval-policy))
         (when-let* ((sandbox-policy
                      (codex-ide--nested-reported-config-value
                       payload
                       'sandboxPolicy)))
           (cons 'sandboxPolicy sandbox-policy))
         (when-let* ((personality
                      (codex-ide--nested-reported-config-value
                       payload
                       'personality)))
           (cons 'personality personality)))))

(defun codex-ide--normalize-sandbox-policy-path (path)
  "Return a canonical string for sandbox policy PATH."
  (and (stringp path)
       (directory-file-name (expand-file-name path))))

(defun codex-ide--normalize-sandbox-policy-roots (roots session)
  "Return canonical ROOTS, omitting SESSION's implicit workspace root."
  (let* ((workspace-root
          (codex-ide--normalize-sandbox-policy-path
           (and session (codex-ide-session-directory session))))
         (root-list (cond
                     ((vectorp roots) (append roots nil))
                     ((listp roots) roots)
                     ((stringp roots) (list roots))))
         (normalized
          (delq nil
                (mapcar #'codex-ide--normalize-sandbox-policy-path
                        root-list))))
    (seq-filter
     (lambda (root)
       (not (equal root workspace-root)))
     normalized)))

(defun codex-ide--normalize-sandbox-policy-flag (policy key)
  "Return non-nil when POLICY has KEY set to a truthy JSON value."
  (let ((value (alist-get key policy)))
    (and value (not (eq value :json-false)))))

(defun codex-ide--normalize-sandbox-policy-for-comparison (policy session)
  "Return POLICY in a canonical form for config mismatch comparison.

App-server reports some sandbox defaults explicitly and treats the thread cwd
as an implicit workspace root.  Normalize those representation differences so
the mismatch warning only reflects meaningful behavior changes."
  (if (not (listp policy))
      policy
    (let* ((type (alist-get 'type policy))
           (roots (codex-ide--normalize-sandbox-policy-roots
                   (alist-get 'writableRoots policy)
                   session))
           (network-access
            (codex-ide--normalize-sandbox-policy-flag policy 'networkAccess))
           (exclude-tmpdir-env-var
            (codex-ide--normalize-sandbox-policy-flag
             policy
             'excludeTmpdirEnvVar))
           (exclude-slash-tmp
            (codex-ide--normalize-sandbox-policy-flag
             policy
             'excludeSlashTmp)))
      (delq nil
            `((type . ,type)
              ,@(when (equal type "workspaceWrite")
                  `((writableRoots . ,roots)))
              ,@(when network-access
                  '((networkAccess . t)))
              ,@(when exclude-tmpdir-env-var
                  '((excludeTmpdirEnvVar . t)))
              ,@(when exclude-slash-tmp
                  '((excludeSlashTmp . t))))))))

(defun codex-ide--normalize-turn-config-value (key value session)
  "Return config VALUE for KEY normalized for comparison in SESSION."
  (pcase key
    ('sandboxPolicy
     (codex-ide--normalize-sandbox-policy-for-comparison value session))
    (_ value)))

(defun codex-ide--turn-config-mismatches (submitted reported &optional session)
  "Return settings where REPORTED disagrees with SUBMITTED."
  (delq nil
        (mapcar
         (lambda (entry)
           (let* ((key (car entry))
                  (submitted-value (cdr entry))
                  (reported-value (alist-get key reported))
                  (normalized-submitted
                   (codex-ide--normalize-turn-config-value
                    key
                    submitted-value
                    session))
                  (normalized-reported
                   (codex-ide--normalize-turn-config-value
                    key
                    reported-value
                    session)))
             (when (and reported-value
                        (not (equal normalized-submitted normalized-reported)))
               (list key submitted-value reported-value))))
         submitted)))

(defun codex-ide--item-reports-turn-config-p (item)
  "Return non-nil when ITEM fields describe the parent turn config."
  (not (equal (alist-get 'type item) "collabAgentToolCall")))

(defun codex-ide--format-turn-config-mismatches (mismatches)
  "Return a compact user-facing string for config MISMATCHES."
  (string-join
   (mapcar
    (lambda (mismatch)
      (format "%s sent %S, app-server reported %S"
              (car mismatch)
              (cadr mismatch)
              (caddr mismatch)))
    mismatches)
   "; "))

(defun codex-ide--check-reported-turn-config (session source payload)
  "Surface mismatches between submitted turn config and reported PAYLOAD."
  (when-let* ((submitted (codex-ide--session-metadata-get
                          session
                          :submitted-turn-config)))
    (let* ((reported (codex-ide--reported-turn-config payload))
           (mismatches (codex-ide--turn-config-mismatches
                        submitted
                        reported
                        session))
           (previous (codex-ide--session-metadata-get
                      session
                      :submitted-turn-config-mismatch)))
      (when mismatches
        (unless (equal mismatches previous)
          (codex-ide--session-metadata-put
           session
           :submitted-turn-config-mismatch
           mismatches)
          (message
           "Codex config mismatch: %s"
           (codex-ide--format-turn-config-mismatches mismatches))
          (codex-ide-log-message
           session
           "Config mismatch after %s: submitted=%S reported=%S payload=%S mismatches=%S"
           source
           submitted
           reported
           payload
           mismatches))))))

(defun codex-ide--send-turn-start (session thread-id payload)
  "Send a `turn/start` request for SESSION THREAD-ID using PAYLOAD."
  (let ((params (codex-ide--turn-start-params session thread-id payload)))
    (codex-ide--session-metadata-put
     session
     :reasoning-effort
     (alist-get 'effort params))
    (codex-ide--session-metadata-put
     session
     :submitted-turn-config
     (codex-ide--turn-config-snapshot params))
    (codex-ide--session-metadata-put
     session
     :submitted-turn-config-mismatch
     nil)
    (codex-ide--request-sync
     session
     "turn/start"
     params)))

(defun codex-ide--after-turn-start-submitted (session payload)
  "Update SESSION state after successfully submitting PAYLOAD."
  (when-let* ((model (codex-ide-config-effective-value 'model session)))
    (codex-ide--set-session-model-name session model)
    (codex-ide--update-header-line session))
  (codex-ide--mark-session-prompt-submitted session)
  (when (alist-get 'included-session-context payload)
    (codex-ide--session-metadata-put session :session-context-sent t)))

(defun codex-ide--submit-queued-prompt (session)
  "Submit SESSION's next queued prompt as a new turn."
  (let* ((queue (codex-ide--queued-prompts session))
	 (entry (car queue))
	 (prompt (plist-get entry :prompt))
	 (payload (plist-get entry :payload))
	 (local-images (plist-get entry :local-images))
	 (thread-id (codex-ide-session-thread-id session))
	 (draft (and (codex-ide--input-prompt-active-p session)
	             (codex-ide--current-input session))))
    (unless (and prompt payload)
      (error "No queued Codex prompt"))
    (codex-ide--set-queued-prompts session (cdr queue))
    (codex-ide-log-message
     session
     "Submitting queued prompt to thread %s (%d chars)"
     thread-id
     (length prompt))
    (codex-ide--delete-running-input-list session)
    (if (codex-ide--input-prompt-active-p session)
	(codex-ide--replace-current-input session prompt)
      (codex-ide--insert-input-prompt session prompt))
    (codex-ide--begin-turn-display
     session
     (alist-get 'context-summary payload)
     nil
     local-images)
    (when (and draft (not (string-empty-p draft)))
      (codex-ide--replace-current-input session draft))
    (codex-ide--refresh-running-input-display session)
    (redisplay)
    (condition-case err
        (progn
          (codex-ide--send-turn-start session thread-id payload)
          (codex-ide--after-turn-start-submitted session payload))
      (error
       (codex-ide-log-message session "Queued prompt submission failed: %s"
                              (error-message-string err))
       (codex-ide--reopen-input-after-submit-error session prompt err)
       (signal (car err) (cdr err))))))

(defun codex-ide--maybe-submit-queued-prompt (session)
  "Submit SESSION's queued prompt if one exists."
  (when (codex-ide--queued-prompt-p session)
    (codex-ide--submit-queued-prompt session)))

(defun codex-ide-annotate-region ()
  "Append the active region and a note to the current Codex prompt draft.
The draft is not submitted; use `codex-ide-submit' when it is ready."
  (interactive)
  (let ((region (codex-ide--buffer-selection-context (current-buffer))))
    (unless region
      (user-error "Select a region to annotate"))
    (let* ((start (alist-get 'start region))
           (end (alist-get 'end region))
           (source (or (buffer-file-name) (buffer-name)))
           (selection (buffer-substring-no-properties start end))
           (note (read-from-minibuffer "Annotation: ")))
      (when (string-empty-p (string-trim note))
        (user-error "Annotation cannot be empty"))
      (let* ((session (codex-ide--ensure-session-for-current-project))
             (annotation
              (concat
               (format "Annotation for %s:%d:%d-%d:%d\nNote: %s\nSelected text:\n"
                       source
                       (alist-get 'start-line region)
                       (alist-get 'start-column region)
                       (alist-get 'end-line region)
                       (alist-get 'end-column region)
                       note)
               (codex-ide-mention-mark-literal selection 0 (length selection)))))
        (with-current-buffer (codex-ide-session-buffer session)
          (save-excursion
            (codex-ide--ensure-input-prompt session)
            (unless (codex-ide--input-prompt-active-p session)
              (user-error "No editable Codex prompt is available"))
            (let ((start (codex-ide-session-input-start-marker session))
                  (end (codex-ide--input-end-position session))
                  (inhibit-read-only t))
              (goto-char end)
              (skip-chars-backward " \t\n\r" start)
              ;; Replace only trailing whitespace to preserve draft properties.
              (codex-ide--with-transcript-render-transaction-at
               (session (current-buffer) (point) :local t)
               (codex-ide-renderer-replace-region
                (point) end
                (if (> (point) start) (concat "\n\n" annotation) annotation))
               (codex-ide--refresh-input-placeholder session)
               (codex-ide--refresh-pending-local-images-display session)
               (codex-ide--transcript-render-context-note-position
                (point-max))))))
        (message "Annotation added; open the session buffer and press C-c RET to send")))))

;;;###autoload
(defun codex-ide-prompt ()
  "Prompt for a Codex message in the minibuffer and submit it from the Codex buffer."
  (interactive)
  (let ((origin-buffer (current-buffer))
        (session (codex-ide--ensure-session-for-current-project)))
    (let ((codex-ide--prompt-origin-buffer origin-buffer))
      (codex-ide--ensure-busy-session-submission-origin session))
    (let* ((buffer (codex-ide-session-buffer session))
           (prompt (read-from-minibuffer
                    (format "Send prompt (%s): " (buffer-name buffer)))))
      (unless (string-empty-p prompt)
        (let ((window (codex-ide-display-buffer
                       buffer
                       codex-ide--display-buffer-other-window-pop-up-action)))
          (with-selected-window window
            (with-current-buffer buffer
              (if (codex-ide-session-input-overlay session)
                  (codex-ide--replace-current-input session prompt)
                (codex-ide--insert-input-prompt session prompt))
              (let ((codex-ide--prompt-origin-buffer origin-buffer))
                (codex-ide--submit-prompt)))))))))

;;;###autoload
(defun codex-ide-previous-prompt-history ()
  "Replace the current prompt with the previous prompt from history."
  (interactive)
  (codex-ide--browse-prompt-history -1))

;;;###autoload
(defun codex-ide-next-prompt-history ()
  "Replace the current prompt with the next prompt from history."
  (interactive)
  (codex-ide--browse-prompt-history 1))

;;;###autoload
(defun codex-ide-previous-prompt-line ()
  "Jump to the previous user prompt line in the session buffer."
  (interactive)
  (codex-ide--goto-prompt-line -1))

;;;###autoload
(defun codex-ide-next-prompt-line ()
  "Jump to the next user prompt line in the session buffer."
  (interactive)
  (codex-ide--goto-prompt-line 1))

(defun codex-ide--ensure-submittable-prompt (prompt &optional local-images)
  "Signal a user error unless PROMPT or LOCAL-IMAGES has content."
  (when (and (string-empty-p (or prompt ""))
             (null local-images))
    (user-error "Prompt is empty")))

(defun codex-ide--submission-local-images (session local-images)
  "Return LOCAL-IMAGES plus SESSION's pending local image paths."
  (append local-images (codex-ide--pending-local-images session)))

(defun codex-ide--submission-image-detail (image-detail)
  "Return the image detail to use for this submission."
  (or image-detail codex-ide-image-detail))

(defun codex-ide--running-prompt-payload
    (session prompt &optional local-images image-detail suppress-context)
  "Build turn payload for PROMPT from SESSION's buffer.

LOCAL-IMAGES and IMAGE-DETAIL are forwarded to
`codex-ide--compose-turn-payload'."
  (with-current-buffer (codex-ide-session-buffer session)
    (codex-ide--compose-turn-payload
     prompt
     :local-images local-images
     :image-detail image-detail
     :suppress-context suppress-context)))

(defun codex-ide--prepare-running-prompt
    (session prompt &optional local-images image-detail)
  "Record and freeze PROMPT for SESSION while a turn is running.

LOCAL-IMAGES and IMAGE-DETAIL are forwarded to the turn payload."
  (codex-ide--ensure-submittable-prompt prompt local-images)
  (codex-ide--push-prompt-history session prompt)
  (let ((payload (codex-ide--running-prompt-payload
                  session
                  prompt
                  local-images
                  image-detail)))
    (unless (eq (current-buffer) (codex-ide-session-buffer session))
      (codex-ide--insert-input-prompt session prompt))
    (codex-ide--freeze-active-input-prompt
     session
     (alist-get 'context-summary payload)
     'steering
     local-images)
    payload))

(defun codex-ide--steer-prompt (&optional prompt local-images image-detail)
  "Submit PROMPT as steering input for the active Codex turn.

LOCAL-IMAGES and IMAGE-DETAIL are forwarded to the app-server input payload."
  (let* ((session (codex-ide--session-for-current-project))
         (thread-id (codex-ide-session-thread-id session))
         (turn-id (codex-ide-session-current-turn-id session))
         (pending-local-images (codex-ide--pending-local-images session))
         (effective-local-images
          (codex-ide--submission-local-images session local-images))
         (effective-image-detail
          (codex-ide--submission-image-detail image-detail))
         prompt-to-send
         payload)
    (unless turn-id
      (user-error "No active Codex turn to steer"))
    (unless thread-id
      (user-error "Codex session has no active thread"))
    (codex-ide--ensure-busy-session-submission-origin session)
    (setq prompt-to-send (codex-ide--prompt-for-submission session prompt))
    (setq payload (codex-ide--prepare-running-prompt
                   session
                   prompt-to-send
                   effective-local-images
                   effective-image-detail))
    (codex-ide-log-message
     session
     "Steering turn %s (%d chars)"
     turn-id
     (length prompt-to-send))
    (condition-case err
        (progn
          (codex-ide--request-sync
           session
           "turn/steer"
           `((threadId . ,thread-id)
             (expectedTurnId . ,turn-id)
             (input . ,(alist-get 'input payload))))
          (codex-ide--mark-session-prompt-submitted session)
          (when (alist-get 'included-session-context payload)
            (codex-ide--session-metadata-put session :session-context-sent t))
          (when pending-local-images
            (codex-ide--clear-pending-local-images session))
          (codex-ide--refresh-running-input-display session)
          (message "Sent steering input to Codex"))
      (error
       (codex-ide-log-message session "Steering prompt failed: %s"
                              (error-message-string err))
       (codex-ide--reopen-input-after-submit-error session prompt-to-send err)
       (signal (car err) (cdr err))))))

(defun codex-ide--queue-prompt (&optional prompt local-images image-detail)
  "Queue PROMPT to run after the active Codex turn finishes.

LOCAL-IMAGES and IMAGE-DETAIL are forwarded to the queued turn payload."
  (let* ((session (codex-ide--session-for-current-project))
         (thread-id (codex-ide-session-thread-id session))
         (turn-id (codex-ide-session-current-turn-id session))
         (pending-local-images (codex-ide--pending-local-images session))
         (effective-local-images
          (codex-ide--submission-local-images session local-images))
         (effective-image-detail
          (codex-ide--submission-image-detail image-detail))
         prompt-to-send
         payload)
    (unless turn-id
      (user-error "No active Codex turn to queue behind"))
    (unless thread-id
      (user-error "Codex session has no active thread"))
    (codex-ide--ensure-busy-session-submission-origin session)
    (setq prompt-to-send (codex-ide--prompt-for-submission session prompt))
    (codex-ide--ensure-submittable-prompt
     prompt-to-send
     effective-local-images)
    (codex-ide--push-prompt-history session prompt-to-send)
    (setq payload (codex-ide--running-prompt-payload
                   session
                   prompt-to-send
                   effective-local-images
                   effective-image-detail))
    (codex-ide--set-queued-prompts
     session
     (append (codex-ide--queued-prompts session)
	     (list (codex-ide--queued-prompt-entry
	            prompt-to-send
	            payload
	            effective-local-images))))
    (when pending-local-images
      (codex-ide--clear-pending-local-images session))
    (when (alist-get 'included-session-context payload)
      (codex-ide--session-metadata-put session :session-context-sent t))
    (when (eq (current-buffer) (codex-ide-session-buffer session))
      (codex-ide--replace-current-input session ""))
    (codex-ide--refresh-running-input-display session)
    (codex-ide-log-message
     session
     "Queued prompt after turn %s (%d chars)"
     turn-id
     (length prompt-to-send))
    (message "Queued prompt for the next Codex turn")))

(defun codex-ide--slash-command-detail-line (session marker text)
  "Insert slash command detail TEXT at MARKER in SESSION's transcript."
  (when (and (stringp text)
             (not (string-empty-p text)))
    (codex-ide--insert-item-detail-text-at-marker
     (codex-ide-session-buffer session) marker
     (codex-ide--item-detail-line text))))

(defun codex-ide--append-slash-command-start (session entry)
  "Append a slash command block for ENTRY in SESSION and return its detail marker."
  (let ((buffer (codex-ide-session-buffer session))
        detail-marker)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((restore-point (codex-ide--input-point-marker session))
               (active-boundary (codex-ide--active-input-boundary-marker buffer))
               (insertion-position (codex-ide--transcript-insertion-position buffer))
               (advance-active-boundary
                (and active-boundary
                     (= insertion-position (marker-position active-boundary)))))
          (codex-ide--with-transcript-render-transaction-at
           (session buffer insertion-position)
           (codex-ide--maybe-save-transcript-position
            insertion-position
            (codex-ide-renderer-append-to-buffer
             ""
             :insertion-point insertion-position
             :restore-point restore-point
             :preserve-point t
             :after-insert
             (lambda (_start _end inserted-at)
               (goto-char inserted-at)
               (codex-ide-renderer-insert-output-spacing)
               (codex-ide-renderer-insert-read-only "\n")
               (codex-ide-renderer-insert-read-only
                "* Running slash-command\n"
                'codex-ide-item-summary-face)
               (let ((range
                      (codex-ide-renderer-insert-read-only
                       (codex-ide--item-detail-line
                        (symbol-name
                         (codex-ide-slash-command-entry-command entry)))
                       'codex-ide-item-detail-face
                       (codex-ide--item-detail-text-properties))))
                 (setq detail-marker (copy-marker (cdr range)))
                 (codex-ide--finish-transcript-append
                  buffer
                  inserted-at
                  (cdr range)
                  active-boundary
                  advance-active-boundary
                  session)))))))))
    detail-marker))

(defun codex-ide--record-slash-command-message (session marker text)
  "Record slash command message TEXT at MARKER in SESSION's transcript."
  (when (stringp text)
    (dolist (line (split-string (string-trim-right text) "\n"))
      (unless (string-empty-p (string-trim line))
        (codex-ide--slash-command-detail-line session marker line)))))

(defun codex-ide--finish-slash-command-block (session marker status)
  "Insert STATUS and trailing spacing at SESSION's slash command MARKER."
  (when (markerp marker)
    (codex-ide--slash-command-detail-line session marker status)
    (codex-ide--insert-agent-text-at-marker
     (codex-ide-session-buffer session) marker "\n")
    (set-marker marker nil)))

(defun codex-ide--format-captured-message (format-string args)
  "Return message text for FORMAT-STRING and ARGS, or nil."
  (when (stringp format-string)
    (apply #'format-message format-string args)))

(cl-defmacro codex-ide--with-slash-command-message-capture ((session marker) &body body)
  "Run BODY while inserting emitted messages at MARKER in SESSION's transcript."
  (declare (indent 1))
  `(let ((orig-message (symbol-function 'message))
         (orig-minibuffer-message (symbol-function 'minibuffer-message)))
     (cl-letf (((symbol-function 'message)
                (lambda (format-string &rest args)
                  (when-let* ((text (codex-ide--format-captured-message
                                     format-string
                                     args)))
                    (codex-ide--record-slash-command-message ,session ,marker text))
                  (apply orig-message format-string args)))
               ((symbol-function 'minibuffer-message)
                (lambda (format-string &rest args)
                  (when-let* ((text (codex-ide--format-captured-message
                                     format-string
                                     args)))
                    (codex-ide--record-slash-command-message ,session ,marker text))
                  (apply orig-minibuffer-message format-string args))))
       ,@body)))

(defun codex-ide--restore-input-prompt-after-slash-command (session)
  "Restore SESSION's empty input prompt after a slash command completes."
  (let ((buffer (codex-ide-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless (codex-ide--input-prompt-active-p session)
          (codex-ide--insert-input-prompt session nil))
        (codex-ide-session-mode-sync-slash-command-minor-mode session)))))

(defun codex-ide--submit-slash-command (session prompt)
  "Submit PROMPT as a slash command for SESSION when applicable.
Return non-nil when PROMPT was a slash command."
  (when-let* ((entry (codex-ide-slash-command-resolve-prompt prompt)))
    (let ((buffer (codex-ide-session-buffer session))
          detail-marker)
      (unless (buffer-live-p buffer)
        (user-error "Current Codex session buffer is no longer live"))
      (condition-case err
          (progn
            (with-current-buffer buffer
              (unless (codex-ide--input-prompt-active-p session)
                (codex-ide--insert-input-prompt session prompt))
              (codex-ide--freeze-active-input-prompt session)
              (setq detail-marker
                    (codex-ide--append-slash-command-start session entry)))
            (with-current-buffer buffer
              (codex-ide--with-slash-command-message-capture (session detail-marker)
                (codex-ide-slash-command-execute-entry entry)))
            (codex-ide--finish-slash-command-block session detail-marker "Success")
            (codex-ide--restore-input-prompt-after-slash-command session)
            t)
        (quit
         (codex-ide--finish-slash-command-block session detail-marker "Interrupted")
         (codex-ide--restore-input-prompt-after-slash-command session)
         (signal (car err) (cdr err)))
        (error
         (codex-ide--finish-slash-command-block
          session detail-marker
          (format "Failed: %s" (error-message-string err)))
         (codex-ide-log-message
          session
          "Slash command submission failed: %s"
          (error-message-string err))
         (codex-ide--reopen-input-after-submit-error session prompt err)
         (signal (car err) (cdr err)))))))

(defun codex-ide--submit-prompt-to-session
    (session &optional prompt local-images image-detail metadata-line suppress-context)
  "Submit PROMPT to SESSION.

LOCAL-IMAGES is a list of local image paths to send with PROMPT.
IMAGE-DETAIL, when non-nil, is forwarded to each image input item.
METADATA-LINE, when non-nil, is rendered beneath the submitted prompt.
When SUPPRESS-CONTEXT is non-nil, omit Emacs session and prompt context."
  (let* ((thread-id (codex-ide-session-thread-id session))
         (pending-local-images (codex-ide--pending-local-images session))
         (effective-local-images
          (codex-ide--submission-local-images session local-images))
         (effective-image-detail
          (codex-ide--submission-image-detail image-detail))
         prompt-to-send
         payload)
    (if (codex-ide-session-current-turn-id session)
        (progn
          (codex-ide--ensure-busy-session-submission-origin session)
          (setq prompt-to-send (codex-ide--prompt-for-submission session prompt))
          (unless (codex-ide--submit-slash-command session prompt-to-send)
            (pcase codex-ide-running-submit-action
              ('queue (codex-ide--queue-prompt
                       prompt-to-send
                       local-images
                       image-detail))
              (_ (codex-ide--steer-prompt
                  prompt-to-send
                  local-images
                  image-detail)))))
      (setq prompt-to-send (codex-ide--prompt-for-submission session prompt))
      (unless (codex-ide--submit-slash-command session prompt-to-send)
        (unless thread-id
          (user-error "Codex session has no active thread"))
        (codex-ide--ensure-submittable-prompt
         prompt-to-send
         effective-local-images)
        (codex-ide--push-prompt-history session prompt-to-send)
        (codex-ide--register-submitted-turn-prompt session prompt-to-send)
        (codex-ide-log-message
         session
         "Sending prompt to thread %s (%d chars)"
         thread-id
         (length prompt-to-send))
        (unless (eq (current-buffer) (codex-ide-session-buffer session))
          (codex-ide--insert-input-prompt session prompt-to-send))
        (setq payload
              (with-current-buffer (codex-ide-session-buffer session)
                (codex-ide--compose-turn-payload
                 prompt-to-send
                 :local-images effective-local-images
                 :image-detail effective-image-detail
                 :suppress-context suppress-context)))
        (codex-ide--begin-turn-display
         session
         (alist-get 'context-summary payload)
         nil
         effective-local-images
         metadata-line)
        (redisplay)
        (condition-case err
            (progn
              (codex-ide--send-turn-start session thread-id payload)
              (codex-ide--after-turn-start-submitted session payload)
              (when pending-local-images
                (codex-ide--clear-pending-local-images session)))
          (error
           (codex-ide-log-message session "Prompt submission failed: %s" (error-message-string err))
           (codex-ide--reopen-input-after-submit-error session prompt-to-send err)
           (signal (car err) (cdr err))))))))

(defun codex-ide--submit-prompt (&optional prompt local-images image-detail)
  "Submit PROMPT to the current Codex session.

LOCAL-IMAGES is a list of local image paths to send with PROMPT.
IMAGE-DETAIL, when non-nil, is forwarded to each image input item."
  (interactive)
  (codex-ide--submit-prompt-to-session
   (codex-ide--session-for-current-project)
   prompt
   local-images
   image-detail))

;;;###autoload
(defun codex-ide-submit ()
  "Submit the current in-buffer prompt to Codex."
  (interactive)
  (codex-ide--submit-prompt))

;;;###autoload
(defun codex-ide-steer ()
  "Submit the current prompt as steering input to the active Codex turn."
  (interactive)
  (codex-ide--steer-prompt))

;;;###autoload
(defun codex-ide-queue ()
  "Queue the current prompt as the next Codex turn."
  (interactive)
  (codex-ide--queue-prompt))

(cl-defun codex-ide-transcript-submit-prompt-to-session
    (session prompt &key local-images image-detail metadata-line suppress-context)
  "Submit PROMPT to exactly SESSION.

LOCAL-IMAGES, IMAGE-DETAIL, METADATA-LINE, and SUPPRESS-CONTEXT are forwarded
to the normal prompt submission path.  This helper is for callers outside the
session buffer that already hold a concrete session object."
  (unless (codex-ide-session-p session)
    (user-error "No Codex session provided"))
  (unless (process-live-p (codex-ide-session-process session))
    (user-error "Codex session process is not running"))
  (let ((buffer (codex-ide-session-buffer session)))
    (unless (buffer-live-p buffer)
      (user-error "Codex session buffer is no longer live"))
    (with-current-buffer buffer
      (when prompt
        (if (codex-ide--input-prompt-active-p session)
            (codex-ide--replace-current-input session prompt)
          (codex-ide--insert-input-prompt session prompt)))
      (let ((codex-ide--prompt-origin-buffer buffer))
        (codex-ide--submit-prompt-to-session
         session
         prompt
         local-images
         image-detail
         metadata-line
         suppress-context)))))

(defun codex-ide-transcript-append-to-buffer (buffer text &optional face properties)
  "Append TEXT to BUFFER as transcript text."
  (codex-ide--append-to-buffer buffer text face properties))

(defun codex-ide-transcript-append-status-block (buffer heading details)
  "Append a status block with HEADING and DETAILS to BUFFER."
  (codex-ide--append-status-block-to-buffer buffer heading details))

(defun codex-ide-transcript-append-metadata-line (buffer text &optional face)
  "Append a muted metadata line with TEXT to BUFFER.
When FACE is non-nil, use it for the inserted line."
  (codex-ide--append-metadata-line-to-buffer buffer text face))

(defun codex-ide-transcript-append-agent-text (buffer text &optional face properties)
  "Append agent-originated TEXT to BUFFER."
  (codex-ide--append-agent-text buffer text face properties))

(defun codex-ide-transcript-update-header-line (&optional session)
  "Refresh the header line for SESSION."
  (codex-ide--update-header-line session))

(defun codex-ide-transcript-render-item-start (&optional session item)
  "Render a newly started ITEM for SESSION."
  (codex-ide--render-item-start session item))

(defun codex-ide-transcript-render-plan-delta (&optional session params)
  "Render a plan delta PARAMS for SESSION."
  (codex-ide--render-plan-delta session params))

(defun codex-ide-transcript-render-reasoning-delta (&optional session params)
  "Render a reasoning summary delta PARAMS for SESSION."
  (codex-ide--render-reasoning-delta session params))

(defun codex-ide-transcript-render-item-completion (&optional session item)
  "Render any completion-only details for ITEM in SESSION."
  (codex-ide--render-item-completion session item))

(defun codex-ide-transcript-ensure-agent-message-prefix (&optional session item-id)
  "Ensure the assistant message prefix has been inserted for ITEM-ID in SESSION."
  (codex-ide--ensure-agent-message-prefix session item-id))

(defun codex-ide-transcript-render-current-agent-message-markdown
    (&optional session item-id allow-trailing-tables)
  "Render the current assistant message for SESSION."
  (codex-ide--render-current-agent-message-markdown
   session
   item-id
   allow-trailing-tables))

(defun codex-ide-transcript-render-current-agent-message-markdown-streaming
    (&optional session item-id)
  "Incrementally render stream-safe markdown for SESSION's current message."
  (codex-ide--render-current-agent-message-markdown-streaming session item-id))

(defun codex-ide-transcript-render-session-error (session values &optional prefix face)
  "Render session error VALUES for SESSION with PREFIX using FACE."
  (codex-ide--render-session-error session values prefix face))

(defun codex-ide-transcript-finish-turn (&optional session closing-note)
  "Reset SESSION after a turn and reopen the prompt."
  (codex-ide--finish-turn session closing-note))

(defun codex-ide-transcript-restore-thread-read-transcript (&optional session thread-read)
  "Replay a stored transcript from THREAD-READ into SESSION."
  (codex-ide--restore-thread-read-transcript session thread-read))

(provide 'codex-ide-transcript)

;;; codex-ide-transcript.el ends here
