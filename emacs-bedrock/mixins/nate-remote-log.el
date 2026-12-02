;;; nate-remote-log.el --- Record slow and failed TRAMP calls to disk -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Every remote file operation in Emacs (file-exists-p, file-attributes,
;; insert-file-contents, write-region, process-file, ...) is dispatched
;; through `tramp-file-name-handler'.  This mixin wraps that one function
;; and appends a JSON line to a daily log file for every call that is
;; slow (>= `nate-remote-log-threshold' seconds), signals an error, or is
;; interrupted with C-g.  Each record says *who* made the call: the
;; running command, the timer (if any), and the Lisp call chain.
;;
;; Logs live in `nate-remote-log-directory', one file per day:
;;   ~/.emacs.d/remote-log/2026-12-02.jsonl
;; They are plain JSON lines, so `jq' works on them too.
;;
;; Commands:
;;   M-x nate-remote-log-report   summarize recent logs (C-u N for N days)
;;   M-x nate-remote-log-open     open today's log file
;;   M-x nate-remote-log-mode     toggle logging
;;
;; Only the outermost remote call is timed: if `file-exists-p' internally
;; triggers three more remote operations, that is one record with
;; "nested": 3.  The exception is a remote call made from a timer while
;; another remote call is already in progress; that one is recorded on
;; its own with "reentrant": true, since it is exactly the situation
;; that produces "Forbidden reentrant call of Tramp".

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)

(declare-function tramp-tramp-file-p "tramp")
(declare-function tramp-dissect-file-name "tramp")
(declare-function tramp-file-name-for-operation "tramp")
(declare-function tramp-file-name-method "tramp")
(declare-function tramp-file-name-user "tramp")
(declare-function tramp-file-name-host "tramp")
(defvar tramp-cleanup-connection-hook)

(defgroup nate-remote-log nil
  "Log slow or failing TRAMP operations."
  :group 'tramp)

(defcustom nate-remote-log-directory (locate-user-emacs-file "remote-log/")
  "Directory where daily remote-call logs are written.  Must be local."
  :type 'directory)

(defcustom nate-remote-log-threshold 0.2
  "Log remote calls that take at least this many seconds.
Errors and quits are always logged.  Set to 0 to log every outermost
remote call (verbose, but a complete record)."
  :type 'number)

(defcustom nate-remote-log-backtrace-depth 25
  "Maximum number of caller frames recorded per call."
  :type 'integer)

;;;; Dynamic state

(defvar nate-remote-log--depth 0
  "Nesting depth of remote calls in progress.  0 means none.")

(defvar nate-remote-log--nested 0
  "Number of nested remote calls made inside the current outermost call.")

(defvar nate-remote-log--timer nil
  "The timer currently running, if any (bound by our timer advice).")

(defvar nate-remote-log--outer-depth 0
  "Value of `nate-remote-log--depth' when the current timer fired.
Non-zero means the timer interrupted an in-progress remote call.")

(defconst nate-remote-log--skip-frames
  '(apply funcall nate-remote-log--around nate-remote-log--record-call
          nate-remote-log--backtrace nate-remote-log--timer-around
          tramp-file-name-handler)
  "Frames that are noise in recorded call chains.")

;;;; Writing

(defun nate-remote-log--json-value (v)
  "Convert V into something `json-serialize' accepts."
  (cond ((null v) :null)
        ((eq v t) t)
        ((stringp v) v)
        ((numberp v) v)
        ((symbolp v) (symbol-name v))
        ((and (listp v) (cl-every #'stringp v)) (vconcat v))
        (t (format "%S" v))))

(defun nate-remote-log--write (plist)
  "Append PLIST as one JSON line to today's log file.  Never signals."
  (condition-case nil
      (let* ((file-name-handler-alist nil) ; local file: never go through TRAMP
             (default-directory temporary-file-directory)
             (dir (expand-file-name nate-remote-log-directory))
             (file (expand-file-name (format-time-string "%F.jsonl") dir))
             (coding-system-for-write 'utf-8-unix)
             (create-lockfiles nil)
             (json (cl-loop for (k v) on plist by #'cddr
                            append (list k (nate-remote-log--json-value v))))
             (line (concat (json-serialize json) "\n")))
        (unless (file-directory-p dir) (make-directory dir t))
        ;; VISIT = 'silent suppresses the "Wrote ..." message.
        (write-region line nil file 'append 'silent))
    (error nil)))

(defun nate-remote-log--now ()
  (format-time-string "%FT%T.%3N%z"))

(defun nate-remote-log--host (file)
  "Return \"method:user@host\" for remote FILE, without touching the network."
  (when (and (stringp file) (tramp-tramp-file-p file))
    (let ((v (tramp-dissect-file-name file 'nodefault)))
      (format "%s:%s%s"
              (or (tramp-file-name-method v) "")
              (if-let* ((u (tramp-file-name-user v))) (concat u "@") "")
              (or (tramp-file-name-host v) "")))))

(defun nate-remote-log--fn-name (fn)
  (cond ((symbolp fn) (symbol-name fn))
        ((byte-code-function-p fn) "<compiled-lambda>")
        ((functionp fn) "<lambda>")
        (t (format "%S" fn))))

(defun nate-remote-log--backtrace ()
  "Return the caller chain of the current remote call, innermost first."
  (let (frames)
    (mapbacktrace
     (lambda (evald func _args _flags)
       (when (and evald (symbolp func)
                  (not (memq func nate-remote-log--skip-frames)))
         (push (symbol-name func) frames)))
     #'nate-remote-log--around)
    (seq-take (nreverse frames) nate-remote-log-backtrace-depth)))

(defun nate-remote-log-event (event &rest props)
  "Log a non-call EVENT (a string) with extra PROPS (a plist)."
  (nate-remote-log--write
   (append (list :kind "event" :time (nate-remote-log--now) :event event
                 :pid (emacs-pid))
           props)))

;;;; The advice

(defun nate-remote-log--record-call (operation args start status err nested)
  (let ((elapsed (- (float-time) start)))
    (when (and (or (not (eq status 'ok))
                   (>= elapsed nate-remote-log-threshold))
               ;; Fast refusals from nate-remote-offline are expected noise.
               (not (eq (car-safe err) 'nate-remote-offline)))
      (let ((file (ignore-errors
                    (apply #'tramp-file-name-for-operation operation args))))
        (nate-remote-log--write
         (list :kind "call"
               :time (nate-remote-log--now)
               :duration (/ (round (* elapsed 1000)) 1000.0)
               :status status
               :error (and err (error-message-string err))
               :op operation
               :host (ignore-errors (nate-remote-log--host file))
               :file (and (stringp file) file)
               :command this-command
               :timer (and nate-remote-log--timer
                           (nate-remote-log--fn-name
                            (timer--function nate-remote-log--timer)))
               :reentrant (and nate-remote-log--timer
                               (> nate-remote-log--outer-depth 0))
               :buffer (buffer-name)
               :nested nested
               :pid (emacs-pid)
               :backtrace (nate-remote-log--backtrace)))))))

(defun nate-remote-log--around (orig operation &rest args)
  "Around advice for `tramp-file-name-handler': time and record the call."
  (if (> nate-remote-log--depth 0)
      ;; Nested call inside one we're already timing: just count it.
      (let ((nate-remote-log--depth (1+ nate-remote-log--depth)))
        (cl-incf nate-remote-log--nested)
        (apply orig operation args))
    (let ((nate-remote-log--depth 1)
          (nate-remote-log--nested 0)
          (start (float-time))
          (status 'nonlocal-exit)       ; stays this way on `throw'
          (err nil))
      (unwind-protect
          (condition-case e
              (prog1 (apply orig operation args)
                (setq status 'ok))
            ;; `debug' keeps `debug-on-error' working as before.
            ((debug t)
             (setq status (if (eq (car e) 'quit) 'quit 'error)
                   err e)
             (signal (car e) (cdr e))))
        (nate-remote-log--record-call
         operation args start status err nate-remote-log--nested)))))

(defun nate-remote-log--timer-around (orig timer)
  "Around advice for `timer-event-handler': note which timer is running.
Also resets the depth so a timer's remote call is recorded on its own
even when it interrupts another remote call."
  (let ((nate-remote-log--outer-depth nate-remote-log--depth)
        (nate-remote-log--depth 0)
        (nate-remote-log--timer timer))
    (funcall orig timer)))

(defun nate-remote-log--on-cleanup (vec)
  "Record that a TRAMP connection was cleaned up (by you or by TRAMP)."
  (nate-remote-log-event
   "tramp-cleanup-connection"
   :host (format "%s:%s" (tramp-file-name-method vec) (tramp-file-name-host vec))
   :command this-command
   :backtrace (seq-take
               (let (frames)
                 (mapbacktrace (lambda (evald func _a _f)
                                 (when (and evald (symbolp func))
                                   (push (symbol-name func) frames))))
                 (nreverse frames))
               nate-remote-log-backtrace-depth)))

;;;###autoload
(define-minor-mode nate-remote-log-mode
  "Log slow, failing and interrupted TRAMP calls to `nate-remote-log-directory'."
  :global t
  (if nate-remote-log-mode
      (progn
        ;; Depth -90: outermost, so it also sees anything other advice does.
        (advice-add 'tramp-file-name-handler :around #'nate-remote-log--around
                    '((depth . -90)))
        (advice-add 'timer-event-handler :around #'nate-remote-log--timer-around)
        (add-hook 'tramp-cleanup-connection-hook #'nate-remote-log--on-cleanup)
        (nate-remote-log-event "logging-started"))
    (advice-remove 'tramp-file-name-handler #'nate-remote-log--around)
    (advice-remove 'timer-event-handler #'nate-remote-log--timer-around)
    (remove-hook 'tramp-cleanup-connection-hook #'nate-remote-log--on-cleanup)
    (nate-remote-log-event "logging-stopped")))

;;;; Reading the logs

(defun nate-remote-log--read-records (days)
  "Return call records from the last DAYS log files, oldest first."
  (let ((file-name-handler-alist nil)
        (dir (expand-file-name nate-remote-log-directory))
        records)
    (dotimes (i days)
      (let ((file (expand-file-name
                   (format-time-string "%F.jsonl" (time-subtract nil (days-to-time i)))
                   dir)))
        (when (file-readable-p file)
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (not (eobp))
              (when-let* ((r (ignore-errors
                               (json-parse-buffer :object-type 'plist
                                                  :array-type 'list
                                                  :null-object nil
                                                  :false-object nil))))
                (when (equal (plist-get r :kind) "call")
                  (push r records)))
              (forward-line 1))))))
    records))

(defun nate-remote-log--culprit (r)
  "Short caller chain for record R: first few non-TRAMP, non-primitive frames."
  (let ((frames (cl-remove-if
                 (lambda (f) (string-match-p
                              "\\`\\(tramp-\\|file-\\|expand-file-name\\|insert-file-contents\\|write-region\\|process-file\\|vc-call-backend\\|vc-call\\)"
                              f))
                 (plist-get r :backtrace))))
    (string-join (seq-take frames 3) " < ")))

;;;###autoload
(defun nate-remote-log-report (&optional days)
  "Summarize logged remote calls from the last DAYS days (default 1).
Rows are grouped by operation, host, trigger and caller, sorted by
total time spent."
  (interactive "p")
  (let ((groups (make-hash-table :test #'equal)))
    (dolist (r (nate-remote-log--read-records (or days 1)))
      (let* ((trigger (or (and (plist-get r :timer)
                               (concat "timer:" (plist-get r :timer)))
                          (plist-get r :command)
                          "-"))
             (key (list (plist-get r :op) (or (plist-get r :host) "?")
                        trigger (nate-remote-log--culprit r)))
             (g (or (gethash key groups) (list 0 0.0 0.0 0)))
             (d (or (plist-get r :duration) 0.0)))
        (puthash key (list (1+ (nth 0 g)) (+ (nth 1 g) d) (max (nth 2 g) d)
                           (+ (nth 3 g) (if (equal (plist-get r :status) "ok") 0 1)))
                 groups)))
    (with-current-buffer (get-buffer-create "*remote-log-report*")
      (nate-remote-log-report-mode)
      (setq tabulated-list-entries
            (let (rows)
              (maphash
               (lambda (k g)
                 (push (list k (vector (format "%.1f" (nth 1 g))
                                       (number-to-string (nth 0 g))
                                       (format "%.2f" (nth 2 g))
                                       (number-to-string (nth 3 g))
                                       (nth 0 k) (nth 1 k) (nth 2 k) (nth 3 k)))
                       rows))
               groups)
              rows))
      (tabulated-list-init-header)
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))

(define-derived-mode nate-remote-log-report-mode tabulated-list-mode "Remote-Log"
  "Summary of slow/failed TRAMP calls."
  (setq tabulated-list-format
        [("Total s" 8 (lambda (a b) (> (string-to-number (aref (cadr a) 0))
                                       (string-to-number (aref (cadr b) 0))))
          :right-align t)
         ("N" 5 (lambda (a b) (> (string-to-number (aref (cadr a) 1))
                                 (string-to-number (aref (cadr b) 1))))
          :right-align t)
         ("Max s" 6 t :right-align t)
         ("Fail" 4 t :right-align t)
         ("Op" 26 t)
         ("Host" 16 t)
         ("Trigger" 28 t)
         ("Caller" 0 t)])
  (setq tabulated-list-sort-key '("Total s" . nil)))

;;;###autoload
(defun nate-remote-log-open ()
  "Open today's remote-call log file."
  (interactive)
  (find-file (expand-file-name (format-time-string "%F.jsonl")
                               nate-remote-log-directory)))

(provide 'nate-remote-log)
;;; nate-remote-log.el ends here
