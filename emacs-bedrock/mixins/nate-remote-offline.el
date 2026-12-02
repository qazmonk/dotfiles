;;; nate-remote-offline.el --- Manually mark TRAMP hosts offline -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; DRAFT v1, manual only.
;;
;; When you know a connection is gone, `M-x remote-offline' marks every
;; known remote host offline (with C-u, pick which ones).  While a host
;; is offline, every remote operation on it is answered locally and
;; instantly; nothing waits on the network:
;;
;;   1. "Pure" operations that only parse file names (file-name-directory,
;;      expand-file-name, file-remote-p, ...) run normally, but with
;;      `non-essential' bound to t so TRAMP refuses to open a connection
;;      if one of them unexpectedly needs one.
;;
;;   2. "Query" operations that callers routinely ask in the background
;;      (file-exists-p, file-attributes, vc-registered, lock-file, ...)
;;      get a safe canned answer: "no", or for
;;      `verify-visited-file-modtime', "unchanged".
;;
;;   3. Everything else (reading, writing, process-file, magit, ...)
;;      signals `nate-remote-offline', a subtype of `remote-file-error'.
;;
;; Marking a host offline also runs `tramp-cleanup-connection' on it.
;; That function only does local work (kills the ssh process, flushes
;; caches), so it can't hang on a dead link.
;;
;; `M-x remote-online' clears the mark; the next remote access opens a
;; fresh connection the normal way.
;;
;; Typical use: Emacs freezes -> C-g -> M-x remote-offline.

;;; Code:

(require 'cl-lib)
(require 'tramp)

(define-error 'nate-remote-offline "Remote host is marked offline" 'remote-file-error)

(defvar nate-remote-offline-hosts nil
  "Host names (strings) currently marked offline.")

(defconst nate-remote-offline--pure-ops
  '(file-remote-p
    file-name-directory file-name-nondirectory file-name-as-directory
    directory-file-name expand-file-name substitute-in-file-name
    abbreviate-file-name file-name-sans-versions unhandled-file-name-directory
    make-auto-save-file-name make-lock-file-name find-backup-file-name
    get-file-buffer dired-uncache
    file-notify-rm-watch file-notify-valid-p)
  "Operations that should not need the connection.
They run through TRAMP with `non-essential' bound to t, so if one does
try to connect, TRAMP gives up and uses the local default handler.")

(defun nate-remote-offline--canned (operation args)
  "Return (VALUE) if OPERATION gets a fake answer while offline, else nil.
ARGS are the operation's arguments."
  (pcase operation
    ((or 'file-exists-p 'file-readable-p 'file-writable-p 'file-executable-p
         'file-directory-p 'file-regular-p 'file-symlink-p
         'file-accessible-directory-p 'file-attributes 'file-modes
         'file-newer-than-file-p 'file-name-case-insensitive-p
         'file-name-all-completions 'file-name-completion
         'vc-registered 'file-locked-p 'lock-file 'unlock-file)
     (list nil))
    ;; Pretend the file on disk is unchanged, so switching to or editing
    ;; the buffer doesn't warn "file changed on disk".
    ('verify-visited-file-modtime (list t))
    ;; Callers expect a string back; don't resolve symlinks.
    ('file-truename (list (car args)))))

(defun nate-remote-offline--host-for (operation args)
  "Return the host of the remote file OPERATION acts on, or nil."
  (let ((file (ignore-errors
                (apply #'tramp-file-name-for-operation operation args))))
    (and (stringp file)
         (tramp-tramp-file-p file)
         (tramp-file-name-host (tramp-dissect-file-name file 'nodefault)))))

(defun nate-remote-offline--around (orig operation &rest args)
  "Around advice for `tramp-file-name-handler': short-circuit offline hosts."
  (let ((host (and nate-remote-offline-hosts ; fast path: nothing offline
                   (nate-remote-offline--host-for operation args))))
    (if (not (and host (member host nate-remote-offline-hosts)))
        (apply orig operation args)
      (if (memq operation nate-remote-offline--pure-ops)
          (let ((non-essential t))
            (apply orig operation args))
        (if-let* ((canned (nate-remote-offline--canned operation args)))
            (car canned)
          (signal 'nate-remote-offline (list host operation)))))))

;;;; Host discovery

(defun nate-remote-offline--known-hosts ()
  "Hosts with a TRAMP connection or a buffer visiting a remote location."
  (let (hosts)
    (dolist (v (tramp-list-connections))
      (push (tramp-file-name-host v) hosts))
    (dolist (buf (buffer-list))
      (let ((f (or (buffer-file-name buf)
                   (buffer-local-value 'default-directory buf))))
        (when (and (stringp f) (tramp-tramp-file-p f))
          (push (tramp-file-name-host (tramp-dissect-file-name f 'nodefault))
                hosts))))
    (delete-dups (delq nil hosts))))

(defun nate-remote-offline--log (event hosts)
  (when (fboundp 'nate-remote-log-event)
    (nate-remote-log-event event :hosts hosts)))

;;;; Commands

;;;###autoload
(defun nate-remote-offline (hosts)
  "Mark HOSTS offline and drop their TRAMP connections.
Interactively, marks every known remote host; with a prefix argument,
asks which ones."
  (interactive
   (let ((known (nate-remote-offline--known-hosts)))
     (list (if current-prefix-arg
               (completing-read-multiple "Mark offline: " known nil nil)
             known))))
  (if (null hosts)
      (message "No remote hosts known")
    (dolist (h hosts) (cl-pushnew h nate-remote-offline-hosts :test #'equal))
    (dolist (v (tramp-list-connections))
      (when (member (tramp-file-name-host v) hosts)
        ;; keep-debug, keep-password
        (ignore-errors (tramp-cleanup-connection v t t))))
    (nate-remote-offline--log "offline" hosts)
    (force-mode-line-update t)
    (message "Offline: %s" (string-join nate-remote-offline-hosts ", "))))

;;;###autoload
(defun nate-remote-online (hosts)
  "Clear the offline mark on HOSTS (all of them, or choose with a prefix)."
  (interactive
   (list (if current-prefix-arg
             (completing-read-multiple "Mark online: " nate-remote-offline-hosts nil t)
           nate-remote-offline-hosts)))
  (setq nate-remote-offline-hosts
        (cl-set-difference nate-remote-offline-hosts hosts :test #'equal))
  (nate-remote-offline--log "online" hosts)
  (force-mode-line-update t)
  (message "Online: %s" (string-join hosts ", ")))

(defalias 'remote-offline #'nate-remote-offline)
(defalias 'remote-online #'nate-remote-online)

;;;; Mode line

(defun nate-remote-offline--mode-line ()
  (when nate-remote-offline-hosts
    (propertize (format " [offline: %s]" (string-join nate-remote-offline-hosts ","))
                'face 'warning)))

(add-to-list 'global-mode-string '(:eval (nate-remote-offline--mode-line)) t)

;;;; Install
;; Default depth: sits inside the logger (depth -90), so the logger still
;; sees anything slow, but skips our fast `nate-remote-offline' refusals.
(advice-add 'tramp-file-name-handler :around #'nate-remote-offline--around)

(provide 'nate-remote-offline)
;;; nate-remote-offline.el ends here
