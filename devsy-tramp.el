;;; devsy-tramp.el --- TRAMP and tramp-rpc integration for devsy/devpod -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: comm, tools, processes

;;; Commentary:
;; Provides seamless TRAMP integration for both `devsy' and `devpod':
;; - Registers custom TRAMP methods `/devsy:<ws>:/path' and `/devpod:<ws>:/path'.
;; - Bridges `/devsy:' and `/devpod:' to `tramp-rpc' (`/rpc:<ws>.devsy:')
;;   when `emacs-tramp-rpc' is installed, with automatic fallback to stdio SSH.
;; - Supports standard `/ssh:<ws>.devsy:' and `/ssh:<ws>.devpod:' connections.
;; - Registers dynamic TRAMP host completion for `devsy', `devpod', `ssh',
;;   `scp', `sshx', and `rpc' (including `.devsy' and `.devpod' domains).

;;; Code:

(require 'cl-lib)
(require 'tramp)
(require 'tramp-sh)
(require 'project)
(require 'devsy-backend)

;;;; Customization

(defcustom devsy-tramp-transport 'auto
  "Default TRAMP transport used when opening workspaces.
- `auto': Use `tramp-rpc' (`/rpc:<ws>.<domain>:') when loaded, else custom
  `/devsy:' or `/devpod:' method.
- `rpc': Always use `tramp-rpc' (`/rpc:<ws>.<domain>:').
- `ssh': Always use built-in SSH (`/ssh:<ws>.<domain>:').
- `method': Always use custom `/devsy:<ws>:' or `/devpod:<ws>:' method."
  :type '(choice (const :tag "Auto (prefer tramp-rpc, fallback to method)" auto)
                 (const :tag "TRAMP-RPC (/rpc:<ws>.devsy:)" rpc)
                 (const :tag "OpenSSH alias (/ssh:<ws>.devsy:)" ssh)
                 (const :tag "Custom TRAMP method (/devsy:<ws>:)" method))
  :group 'devsy)

(defcustom devsy-tramp-bridge-to-rpc t
  "When non-nil, bridge `/devsy:' and `/devpod:' paths to `/rpc:' if available.
Requires `emacs-tramp-rpc' (`tramp-rpc') to be loaded."
  :type 'boolean
  :group 'devsy)

(defcustom devsy-tramp-default-folder "/workspaces"
  "Fallback remote directory when workspace metadata omits a folder."
  :type 'string
  :group 'devsy)

(defcustom devsy-tramp-shell-backend 'auto
  "Preferred terminal/shell backend when opening a workspace shell."
  :type '(choice (const :tag "Auto (vterm -> eat -> eshell)" auto)
                 (const :tag "vterm" vterm)
                 (const :tag "eat" eat)
                 (const :tag "eshell" eshell)
                 (const :tag "shell" shell))
  :group 'devsy)

;;;; RPC Detection & Path Construction

(defun devsy-tramp-rpc-available-p ()
  "Return non-nil if `emacs-tramp-rpc' (`/rpc:') is loaded and registered."
  (and (or (featurep 'tramp-rpc)
           (assoc "rpc" tramp-methods))
       t))

(defun devsy-tramp-ssh-host (workspace)
  "Return the OpenSSH config host alias for WORKSPACE.
Format is `<id>.devsy' for devsy workspaces and `<id>.devpod' for devpod."
  (let ((id (devsy-workspace-id workspace))
        (bk (devsy-workspace-backend workspace)))
    (format "%s.%s" id (if (eq bk 'devpod) "devpod" "devsy"))))

(defun devsy-tramp-effective-transport (&optional transport)
  "Resolve TRANSPORT (or `devsy-tramp-transport') into `rpc', `ssh', or `method'."
  (let ((mode (or transport devsy-tramp-transport)))
    (pcase mode
      ('auto (if (devsy-tramp-rpc-available-p) 'rpc 'method))
      ('rpc 'rpc)
      ('ssh 'ssh)
      ('method 'method)
      (_ 'method))))

(defun devsy-tramp-make-path (workspace &optional folder transport)
  "Build a TRAMP path string for WORKSPACE at FOLDER using TRANSPORT."
  (let* ((bk (devsy-workspace-backend workspace))
         (id (devsy-workspace-id workspace))
         (dir (or (and folder (not (string-empty-p folder)) folder)
                  (let ((f (devsy-workspace-folder workspace)))
                    (if (and f (not (string-empty-p f))) f devsy-tramp-default-folder))))
         (eff (devsy-tramp-effective-transport transport)))
    (pcase eff
      ('rpc (format "/rpc:%s:%s" (devsy-tramp-ssh-host workspace) dir))
      ('ssh (format "/ssh:%s:%s" (devsy-tramp-ssh-host workspace) dir))
      ('method (format "/%s:%s:%s"
                       (if (eq bk 'devpod) "devpod" "devsy")
                       id dir)))))

(defun devsy-tramp-resolve-path (path)
  "Resolve TRAMP PATH, bridging `/devsy:' and `/devpod:' to `/rpc:' when active.
If `devsy-tramp-bridge-to-rpc' is non-nil and `tramp-rpc' is available,
rewrites `/devsy:<ws>:<dir>' to `/rpc:<ws>.devsy:<dir>' and
`/devpod:<ws>:<dir>' to `/rpc:<ws>.devpod:<dir>'."
  (if (and devsy-tramp-bridge-to-rpc
           (devsy-tramp-rpc-available-p)
           (stringp path)
           (string-match "\\`/\\(devsy\\|devpod\\):\\([^:/|]+\\):\\(.*\\)\\'" path))
      (format "/rpc:%s.%s:%s"
              (match-string 2 path)
              (match-string 1 path)
              (match-string 3 path))
    path))

(defcustom devsy-tramp-nonblocking-completion t
  "Non-nil means TRAMP completion returns cached workspaces immediately.
When cache is stale, a background async refresh is triggered so pressing
TAB in `find-file' never freezes Emacs."
  :type 'boolean
  :group 'devsy)

;;;; Dynamic TRAMP Completion Functions

(defun devsy-tramp--workspaces-for-completion (backend)
  "Return workspaces for BACKEND without freezing the UI when nonblocking."
  (if devsy-tramp-nonblocking-completion
      (devsy-backend-list-workspaces-cached backend)
    (devsy-backend-list-workspaces backend t)))

(defun devsy-tramp--complete-devsy-workspaces (&optional _ignored)
  "Return TRAMP completion candidates for `devsy' workspaces."
  (mapcar (lambda (ws) (list nil (devsy-workspace-id ws)))
          (devsy-tramp--workspaces-for-completion 'devsy)))

(defun devsy-tramp--complete-devpod-workspaces (&optional _ignored)
  "Return TRAMP completion candidates for `devpod' workspaces."
  (mapcar (lambda (ws) (list nil (devsy-workspace-id ws)))
          (devsy-tramp--workspaces-for-completion 'devpod)))

(defun devsy-tramp--complete-ssh-domain-hosts (&optional _ignored)
  "Return TRAMP host completions for `<ws>.devsy' and `<ws>.devpod' domains."
  (let (hosts)
    (dolist (ws (devsy-tramp--workspaces-for-completion 'devsy))
      (push (list nil (format "%s.devsy" (devsy-workspace-id ws))) hosts))
    (dolist (ws (devsy-tramp--workspaces-for-completion 'devpod))
      (push (list nil (format "%s.devpod" (devsy-workspace-id ws))) hosts))
    (nreverse hosts)))

(defun devsy-tramp-buffer-workspace-id (&optional dir)
  "Extract the workspace ID from TRAMP DIR (or `default-directory'), or nil.
Recognizes `/devsy:<ws>:', `/devpod:<ws>:', `/ssh:<ws>.devsy:',
`/ssh:<ws>.devpod:', `/rpc:<ws>.devsy:', and `/rpc:<ws>.devpod:'."
  (let ((path (or dir default-directory)))
    (when (stringp path)
      (cond
       ((string-match "\\`/\\(?:devsy\\|devpod\\):\\([^:/|]+\\):" path)
        (match-string 1 path))
       ((string-match "\\`/\\(?:ssh\\|sshx\\|scp\\|rpc\\):\\(?:[^@:/|]+@\\)?\\([^:/|]+\\)\\.\\(?:devsy\\|devpod\\):" path)
        (match-string 1 path))))))

(defun devsy-tramp-cleanup-workspace (workspace)
  "Flush cached TRAMP connections and properties for WORKSPACE."
  (let* ((id (devsy-workspace-id workspace))
         (bk (devsy-workspace-backend workspace))
         (method (if (eq bk 'devpod) "devpod" "devsy"))
         (ssh-host (devsy-tramp-ssh-host workspace))
         (vecs (list (make-tramp-file-name :method method :host id)
                     (make-tramp-file-name :method "ssh" :host ssh-host)
                     (make-tramp-file-name :method "rpc" :host ssh-host))))
    (dolist (vec vecs)
      (ignore-errors (tramp-cleanup-connection vec t t)))))

(defun devsy-tramp--append-completion-fn (method fn)
  "Append (FN \"\") to TRAMP completion functions for METHOD without duplicates."
  (let* ((existing (tramp-get-completion-function method))
         (entry (list fn "")))
    (unless (member entry existing)
      (tramp-set-completion-function method (append existing (list entry))))))

;;;; TRAMP Method Registration

(defvar devsy-tramp--enabled nil
  "Non-nil once `devsy-tramp-enable' has registered methods and completions.")

;;;###autoload
(defun devsy-tramp-enable ()
  "Register `devsy' and `devpod' TRAMP methods and dynamic host completions.
Also adds `<ws>.devsy' and `<ws>.devpod' completions to `ssh', `scp',
`sshx', and `rpc' TRAMP methods."
  (interactive)
  ;; 1. Custom `devsy' TRAMP method using `devsy workspace ssh'
  (setf (alist-get "devsy" tramp-methods nil nil #'string=)
        `((tramp-login-program ,devsy-executable)
          (tramp-login-args (("workspace") ("ssh") ("%h")))
          (tramp-remote-shell ,tramp-default-remote-shell)
          (tramp-remote-shell-login ("-l"))
          (tramp-remote-shell-args ("-i" "-c"))
          (tramp-direct-async-process t)))

  ;; 2. Custom `devpod' TRAMP method using `devpod ssh'
  (setf (alist-get "devpod" tramp-methods nil nil #'string=)
        `((tramp-login-program ,devsy-devpod-executable)
          (tramp-login-args (("ssh") ("%h")))
          (tramp-remote-shell ,tramp-default-remote-shell)
          (tramp-remote-shell-login ("-l"))
          (tramp-remote-shell-args ("-i" "-c"))
          (tramp-direct-async-process t)))

  ;; 3. Dynamic completions for `devsy' and `devpod' methods
  (tramp-set-completion-function
   "devsy" '((devsy-tramp--complete-devsy-workspaces "")))
  (tramp-set-completion-function
   "devpod" '((devsy-tramp--complete-devpod-workspaces "")))

  ;; 4. Append `.devsy' & `.devpod' domain completions to ssh/scp/sshx (and rpc when loaded)
  (dolist (method '("ssh" "scp" "sshx"))
    (devsy-tramp--append-completion-fn method #'devsy-tramp--complete-ssh-domain-hosts))
  (if (devsy-tramp-rpc-available-p)
      (devsy-tramp--append-completion-fn "rpc" #'devsy-tramp--complete-ssh-domain-hosts)
    (with-eval-after-load 'tramp-rpc
      (devsy-tramp--append-completion-fn "rpc" #'devsy-tramp--complete-ssh-domain-hosts)))

  (setq devsy-tramp--enabled t))

;;;; Interactive Remote Open Helpers

(defun devsy-tramp-open-dired (workspace &optional transport)
  "Open Dired in WORKSPACE root via TRAMP using TRANSPORT."
  (let ((path (devsy-tramp-resolve-path
               (devsy-tramp-make-path workspace nil transport))))
    (dired path)))

(defun devsy-tramp-find-file (workspace &optional transport)
  "Run `find-file' rooted in WORKSPACE via TRAMP using TRANSPORT."
  (let ((default-directory (file-name-as-directory
                            (devsy-tramp-resolve-path
                             (devsy-tramp-make-path workspace nil transport)))))
    (call-interactively #'find-file)))

(defun devsy-tramp-open-project (workspace &optional transport)
  "Open WORKSPACE via `project-find-file' over TRAMP using TRANSPORT."
  (let ((default-directory (file-name-as-directory
                            (devsy-tramp-resolve-path
                             (devsy-tramp-make-path workspace nil transport)))))
    (call-interactively #'project-find-file)))

(defvar eshell-buffer-name)

(defun devsy-tramp-shell (workspace &optional transport)
  "Open an interactive shell inside WORKSPACE using `devsy-tramp-shell-backend'.
Optional TRANSPORT overrides `devsy-tramp-transport'."
  (let* ((default-directory (file-name-as-directory
                             (devsy-tramp-resolve-path
                              (devsy-tramp-make-path workspace nil transport))))
         (buf-name (format "*devsy-shell:%s*" (devsy-workspace-id workspace)))
         (choice (pcase devsy-tramp-shell-backend
                   ('auto (cond
                           ((fboundp 'vterm) 'vterm)
                           ((fboundp 'eat) 'eat)
                           (t 'eshell)))
                   (other other))))
    (pcase choice
      ('vterm (if (fboundp 'vterm)
                  (funcall #'vterm buf-name)
                (user-error "Package `vterm' is not installed")))
      ('eat (if (fboundp 'eat)
                (funcall #'eat nil nil)
              (user-error "Package `eat' is not installed")))
      ('shell (shell buf-name))
      (_ (let ((eshell-buffer-name buf-name))
           (eshell))))))

(defun devsy-tramp-copy-path (workspace &optional transport)
  "Copy the resolved TRAMP path for WORKSPACE using TRANSPORT to the kill ring."
  (let ((path (devsy-tramp-resolve-path
               (devsy-tramp-make-path workspace nil transport))))
    (kill-new path)
    (message "Copied TRAMP path: %s" path)
    path))

(provide 'devsy-tramp)
;;; devsy-tramp.el ends here
