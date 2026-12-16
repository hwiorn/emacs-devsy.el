;;; devsy-backend.el --- Backend abstraction for devsy and devpod -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, processes, containers

;;; Commentary:
;; Pluggable CLI backend layer supporting `devsy' as the primary backend
;; and legacy `devpod' as a compatibility adapter.  Provides structured
;; JSON parsing, sync/async process execution, workspace/provider/context/
;; snapshot operations, and A->B remote workspace migration.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'devsy-auth)

;;;; Customization

(defgroup devsy nil
  "Emacs interface for devsy and devpod devcontainer workspaces."
  :group 'tools
  :prefix "devsy-")

(defcustom devsy-backend 'auto
  "Active CLI backend to use.
When set to `auto', prefer `devsy' if installed, falling back to `devpod'."
  :type '(choice (const :tag "Auto-detect (prefer devsy)" auto)
                 (const :tag "devsy" devsy)
                 (const :tag "devpod (legacy)" devpod))
  :group 'devsy)

(defcustom devsy-executable "devsy"
  "Path or name of the `devsy' executable."
  :type 'string
  :group 'devsy)

(defcustom devsy-devpod-executable "devpod"
  "Path or name of the `devpod' executable."
  :type 'string
  :group 'devsy)

(defcustom devsy-context-name nil
  "Active context override passed via `--context'.
When nil, use the backend's current default context."
  :type '(choice (const :tag "Backend default" nil)
                 (string :tag "Context name"))
  :group 'devsy)

(defcustom devsy-provider-name nil
  "Active provider override passed via `--provider'.
When nil, use the backend's current default provider."
  :type '(choice (const :tag "Backend default" nil)
                 (string :tag "Provider name"))
  :group 'devsy)

(defcustom devsy-cache-ttl 5
  "Seconds to cache workspace listings for TRAMP/minibuffer completion."
  :type 'integer
  :group 'devsy)

(defcustom devsy-sync-timeout 5.0
  "Maximum seconds to wait for synchronous CLI calls before aborting.
Prevents Emacs UI freezes when a remote provider or network hangs."
  :type 'number
  :group 'devsy)

;;;; Data Structures

(cl-defstruct (devsy-workspace (:copier nil))
  "Normalized representation of a devsy or devpod workspace."
  id
  (status "Unknown")
  (provider "")
  (source "")
  (ide "none")
  (folder "")
  (last-used "")
  (backend 'devsy)
  raw)

(cl-defstruct (devsy-provider (:copier nil))
  "Normalized representation of a devsy or devpod provider."
  name
  (source "")
  (initialized nil)
  (default-p nil)
  (backend 'devsy)
  raw)

(cl-defstruct (devsy-context (:copier nil))
  "Normalized representation of a devsy or devpod context."
  name
  (default-p nil)
  (backend 'devsy)
  raw)

(cl-defstruct (devsy-snapshot (:copier nil))
  "Normalized representation of a devsy workspace snapshot."
  id
  (workspace-id "")
  (provider "")
  (created-at "")
  (message "")
  (backend 'devsy)
  raw)

;;;; Internal Cache

(defvar devsy-backend--workspace-cache (make-hash-table :test 'equal)
  "Cache mapping `(BACKEND CONTEXT PROVIDER)' to `(TIMESTAMP . WORKSPACES)'.")

(defun devsy-backend--cache-key (backend)
  "Return composite cache key isolating BACKEND, context, and provider."
  (list (or backend (devsy-backend-active))
        devsy-context-name
        devsy-provider-name))

(defun devsy-backend-clear-cache ()
  "Clear cached workspace listings."
  (interactive)
  (clrhash devsy-backend--workspace-cache))

;;;; Backend Detection & Resolution

(defun devsy-backend-executable (backend)
  "Return the CLI executable for BACKEND (`devsy' or `devpod')."
  (pcase backend
    ('devsy devsy-executable)
    ('devpod devsy-devpod-executable)
    (_ (user-error "Unknown devsy backend: %S" backend))))

(defun devsy-backend-available-p (backend)
  "Return non-nil if BACKEND executable is available on `exec-path'."
  (and (executable-find (devsy-backend-executable backend)) t))

(defun devsy-backend-active ()
  "Resolve the currently active backend symbol (`devsy' or `devpod')."
  (pcase devsy-backend
    ('devsy 'devsy)
    ('devpod 'devpod)
    ('auto (cond
            ((devsy-backend-available-p 'devsy) 'devsy)
            ((devsy-backend-available-p 'devpod) 'devpod)
            (t 'devsy)))
    (_ 'devsy)))

(defun devsy-backend-supports-p (backend feature)
  "Return non-nil if BACKEND supports FEATURE."
  (pcase (cons backend feature)
    (`(devsy . ,_) t)
    (`(devpod . snapshot) nil)
    (`(devpod . machine) nil)
    (`(devpod . ,_) t)
    (_ nil)))

;;;; CLI Argument Construction

(defun devsy-backend--global-args (backend &optional include-provider)
  "Return global CLI flags for BACKEND.
When INCLUDE-PROVIDER is non-nil and `devsy-provider-name' is set,
include `--provider'."
  (let (args)
    (when (and devsy-context-name (not (string-empty-p devsy-context-name)))
      (setq args (append args (list "--context" devsy-context-name))))
    (when (and include-provider
               devsy-provider-name
               (not (string-empty-p devsy-provider-name))
               (eq backend 'devsy))
      (setq args (append args (list "--provider" devsy-provider-name))))
    args))

(defun devsy-backend-build-args (backend operation &rest params)
  "Build CLI argument list for BACKEND and OPERATION with PARAMS."
  (let* ((include-prov (memq operation '(workspace-list)))
         (global (devsy-backend--global-args backend include-prov)))
    (append
     global
     (pcase (cons backend operation)
       ;; Workspaces
       ('(devsy . workspace-list)
        '("workspace" "list" "--result-format" "json" "--no-status"))
       ('(devpod . workspace-list)
        '("list" "--output" "json"))

       ('(devsy . workspace-up)
        (let* ((source (nth 0 params))
               (opts (nth 1 params))
               (args (list "workspace" "up")))
          (when (and source (not (string-empty-p source)))
            (setq args (append args (list source))))
          (setq args (append args (list "--ide" (or (plist-get opts :ide) "none"))))
          (when (plist-get opts :provider)
            (setq args (append args (list "--provider" (plist-get opts :provider)))))
          (when (plist-get opts :id)
            (setq args (append args (list "--id" (plist-get opts :id)))))
          (when (plist-get opts :detach)
            (setq args (append args (list "--detach"))))
          (when (plist-get opts :from-snapshot)
            (setq args (append args (list "--from-snapshot" (plist-get opts :from-snapshot)))))
          (when (plist-get opts :recreate)
            (setq args (append args (list "--recreate"))))
          args))
       ('(devpod . workspace-up)
        (let* ((source (nth 0 params))
               (opts (nth 1 params))
               (args (list "up")))
          (when (and source (not (string-empty-p source)))
            (setq args (append args (list source))))
          (setq args (append args (list "--ide" (or (plist-get opts :ide) "none"))))
          (when (plist-get opts :provider)
            (setq args (append args (list "--provider" (plist-get opts :provider)))))
          (when (plist-get opts :id)
            (setq args (append args (list "--id" (plist-get opts :id)))))
          (when (plist-get opts :recreate)
            (setq args (append args (list "--recreate"))))
          args))

       ('(devsy . workspace-stop)
        (list "workspace" "stop" (nth 0 params)))
       ('(devpod . workspace-stop)
        (list "stop" (nth 0 params)))

       ('(devsy . workspace-delete)
        (let* ((id (nth 0 params))
               (opts (nth 1 params))
               (args (list "workspace" "delete" id)))
          (when (plist-get opts :force)
            (setq args (append args (list "--force"))))
          (when (plist-get opts :remove-volumes)
            (setq args (append args (list "--remove-volumes"))))
          args))
       ('(devpod . workspace-delete)
        (let* ((id (nth 0 params))
               (opts (nth 1 params))
               (args (list "delete" id)))
          (when (plist-get opts :force)
            (setq args (append args (list "--force"))))
          args))

       ('(devsy . workspace-describe)
        (list "workspace" "describe" (nth 0 params) "--result-format" "json"))
       ('(devpod . workspace-describe)
        (list "status" (nth 0 params) "--output" "json"))

       ('(devsy . workspace-logs)
        (let ((id (nth 0 params))
              (follow (plist-get (nth 1 params) :follow)))
          (append (list "workspace" "logs" id)
                  (when follow (list "--follow")))))
       ('(devpod . workspace-logs)
        (list "logs" (nth 0 params)))

       ('(devsy . workspace-exec)
        (append (list "workspace" "exec" (nth 0 params) "--") (nth 1 params)))
       ('(devpod . workspace-exec)
        (append (list "ssh" (nth 0 params) "--command"
                      (mapconcat #'shell-quote-argument (nth 1 params) " "))))

       ('(devsy . workspace-rename)
        (list "workspace" "rename" (nth 0 params) (nth 1 params)))

       ('(devsy . workspace-forward-port)
        (list "workspace" "ssh" (nth 0 params) "-L" (nth 1 params)))
       ('(devpod . workspace-forward-port)
        (list "ssh" (nth 0 params) "-L" (nth 1 params)))

       ;; Providers
       ('(devsy . provider-list)
        '("provider" "list" "--result-format" "json" "--no-status"))
       ('(devpod . provider-list)
        '("provider" "list" "--output" "json"))
       ('(devsy . provider-get)
        (list "provider" "get" (nth 0 params) "--result-format" "json"))
       ('(devpod . provider-get)
        (list "provider" "options" (nth 0 params) "--output" "json"))
       ('(devsy . provider-set-option)
        (list "provider" "set" (nth 0 params) "-o" (format "%s=%s" (nth 1 params) (nth 2 params))))
       ('(devpod . provider-set-option)
        (list "provider" "set-options" (nth 0 params) "-o" (format "%s=%s" (nth 1 params) (nth 2 params))))
       ('(devsy . provider-use)
        (list "provider" "use" (nth 0 params)))
       ('(devpod . provider-use)
        (list "provider" "use" (nth 0 params)))
       ('(devsy . provider-add)
        (let ((source (nth 0 params))
              (name (nth 1 params)))
          (append (list "provider" "add" source)
                  (when (and name (not (string-empty-p name)))
                    (list "--name" name)))))
       ('(devpod . provider-add)
        (let ((source (nth 0 params))
              (name (nth 1 params)))
          (append (list "provider" "add" source)
                  (when (and name (not (string-empty-p name)))
                    (list "--name" name)))))
       ('(devsy . provider-delete)
        (list "provider" "delete" (nth 0 params)))
       ('(devpod . provider-delete)
        (list "provider" "delete" (nth 0 params)))

       ;; Contexts
       ('(devsy . context-list)
        '("context" "list" "--result-format" "json" "--no-status"))
       ('(devpod . context-list)
        '("context" "list" "--output" "json"))
       ('(devsy . context-get)
        (list "context" "get" (nth 0 params) "--result-format" "json"))
       ('(devpod . context-get)
        (list "context" "options" "--output" "json"))
       ('(devsy . context-set-option)
        (list "context" "set" (nth 0 params) "-o" (format "%s=%s" (nth 1 params) (nth 2 params))))
       ('(devpod . context-set-option)
        (list "context" "set-options" "-o" (format "%s=%s" (nth 1 params) (nth 2 params))))
       ('(devsy . context-use)
        (list "context" "use" (nth 0 params)))
       ('(devpod . context-use)
        (list "context" "use" (nth 0 params)))
       ('(devsy . context-create)
        (list "context" "create" (nth 0 params)))
       ('(devpod . context-create)
        (list "context" "create" (nth 0 params)))
       ('(devsy . context-delete)
        (list "context" "delete" (nth 0 params)))
       ('(devpod . context-delete)
        (list "context" "delete" (nth 0 params)))

       ;; Snapshots (devsy only)
       ('(devsy . snapshot-list)
        '("snapshot" "list" "--result-format" "json" "--no-status"))
       ('(devsy . snapshot-create)
        (let ((ws-id (nth 0 params))
              (msg (nth 1 params)))
          (append (list "snapshot" "create" ws-id "--result-format" "json")
                  (when (and msg (not (string-empty-p msg)))
                    (list "--message" msg)))))
       ('(devsy . snapshot-restore)
        (let ((snap-ref (nth 0 params))
              (target-provider (nth 1 params))
              (ws-id (nth 2 params)))
          (append (list "snapshot" "restore" snap-ref)
                  (when (and target-provider (not (string-empty-p target-provider)))
                    (list "--target-provider" target-provider))
                  (when (and ws-id (not (string-empty-p ws-id)))
                    (list "--workspace-id" ws-id)))))
       ('(devsy . snapshot-delete)
        (list "snapshot" "delete" (nth 0 params)))

       (_ (user-error "Operation %S is not supported on backend %S" operation backend))))))

;;;; Process Execution (Timeout-Guarded Sync & Non-Blocking Async)

(defun devsy-backend-run-sync (backend args &optional allow-fail timeout)
  "Run BACKEND CLI synchronously with ARGS and return stdout string.
Aborts after TIMEOUT seconds (default `devsy-sync-timeout') to prevent
Emacs freezes.  If ALLOW-FAIL is nil and the process fails or times out,
signal a `user-error'."
  (let* ((exe (devsy-backend-executable backend))
         (limit (or timeout devsy-sync-timeout))
         (process-environment (devsy-auth-process-environment))
         (out-buf (generate-new-buffer " *devsy-sync-out*"))
         (err-buf (generate-new-buffer " *devsy-sync-err*"))
         (timed-out nil)
         (proc nil))
    (unwind-protect
        (progn
          (setq proc
                (make-process
                 :name (format "devsy-sync-%s" backend)
                 :buffer out-buf
                 :stderr err-buf
                 :command (cons exe args)
                 :connection-type 'pipe
                 :sentinel #'ignore
                 :noquery t))
          (let ((deadline (+ (float-time) limit)))
            (while (and (process-live-p proc) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (when (process-live-p proc)
            (setq timed-out t)
            (delete-process proc))
          (unless timed-out
            (while (accept-process-output proc 0.01)))
          (let ((status (and (not timed-out) (process-exit-status proc)))
                (stdout (with-current-buffer out-buf (buffer-string)))
                (stderr (string-trim (with-current-buffer err-buf (buffer-string)))))
            (cond
             ((and (not timed-out) (integerp status) (zerop status))
              stdout)
             (allow-fail nil)
             (timed-out
              (user-error "%s timed out after %.1fs: %s"
                          exe limit (mapconcat #'identity args " ")))
             (t
              (user-error "%s failed (exit %s): %s"
                          exe status
                          (if (string-empty-p stderr) (string-trim stdout) stderr))))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p out-buf) (kill-buffer out-buf))
      (when (buffer-live-p err-buf) (kill-buffer err-buf)))))

(defun devsy-backend-run-async-capture (backend args callback)
  "Run BACKEND CLI asynchronously with ARGS and invoke CALLBACK.
CALLBACK receives `(EXIT-CODE STDOUT STDERR)'.  Never blocks the UI."
  (let* ((exe (devsy-backend-executable backend))
         (process-environment (devsy-auth-process-environment))
         (out-buf (generate-new-buffer " *devsy-async-out*"))
         (err-buf (generate-new-buffer " *devsy-async-err*")))
    (condition-case err
        (make-process
         :name (format "devsy-async-%s" backend)
         :buffer out-buf
         :stderr err-buf
         :command (cons exe args)
         :connection-type 'pipe
         :noquery t
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((code (process-exit-status proc))
                   (stdout (if (buffer-live-p out-buf)
                               (with-current-buffer out-buf (buffer-string))
                             ""))
                   (stderr (if (buffer-live-p err-buf)
                               (with-current-buffer err-buf (buffer-string))
                             "")))
               (when (buffer-live-p out-buf) (kill-buffer out-buf))
               (when (buffer-live-p err-buf) (kill-buffer err-buf))
               (when callback
                 (funcall callback code stdout stderr))))))
      (error
       (when (buffer-live-p out-buf) (kill-buffer out-buf))
       (when (buffer-live-p err-buf) (kill-buffer err-buf))
       (when callback
         (funcall callback -1 "" (error-message-string err)))
       nil))))

(defun devsy-backend-run-async (backend args &optional buffer-name callback)
  "Run BACKEND CLI asynchronously with ARGS in BUFFER-NAME.
When CALLBACK is non-nil, invoke `(funcall CALLBACK exit-status buffer)'
after the process finishes."
  (let* ((exe (devsy-backend-executable backend))
         (process-environment (devsy-auth-process-environment))
         (buf (get-buffer-create (or buffer-name (format "*%s-output*" backend)))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (unless (bobp) (insert "\n"))
        (insert (format "$ %s %s\n" exe (mapconcat #'identity args " ")))))
    (let ((proc (make-process
                 :name (format "devsy-%s" backend)
                 :buffer buf
                 :command (cons exe args)
                 :connection-type 'pipe
                 :noquery t)))
      (set-process-sentinel
       proc
       (lambda (process _event)
         (when (memq (process-status process) '(exit signal))
           (devsy-backend-clear-cache)
           (when callback
             (funcall callback (process-exit-status process) (process-buffer process))))))
      proc)))

;;;; JSON Parsing

(defun devsy-backend--safe-json-parse (text)
  "Safely parse JSON TEXT into Lisp alists/lists, returning nil on empty input."
  (let ((trimmed (and (stringp text) (string-trim text))))
    (when (and trimmed (not (string-empty-p trimmed)))
      (condition-case nil
          (json-parse-string trimmed
                             :object-type 'alist
                             :array-type 'list
                             :null-object nil
                             :false-object nil)
        (json-error nil)))))

(defun devsy-backend--extract-source (source-obj)
  "Extract a human-readable source string from SOURCE-OBJ alist or string."
  (cond
   ((stringp source-obj) source-obj)
   ((listp source-obj)
    (or (alist-get 'gitRepository source-obj)
        (alist-get 'localFolder source-obj)
        (alist-get 'image source-obj)
        (alist-get 'raw source-obj)
        ""))
   (t "")))

(defun devsy-backend--extract-folder (item)
  "Extract workspace container folder from ITEM alist."
  (or (alist-get 'workspaceFolder item)
      (alist-get 'folder item)
      (let ((id (alist-get 'id item)))
        (if (stringp id) (format "/workspaces/%s" id) "/workspaces"))))

(defun devsy-backend--json-array-p (obj)
  "Return non-nil if parsed JSON OBJ is a JSON array (not an object alist)."
  (and (listp obj)
       (not (and (consp (car obj)) (symbolp (caar obj))))))

(defun devsy-backend-parse-workspaces (backend json-text)
  "Parse JSON-TEXT into a list of `devsy-workspace' structs for BACKEND."
  (let ((parsed (devsy-backend--safe-json-parse json-text)))
    (when (devsy-backend--json-array-p parsed)
      (mapcar
       (lambda (item)
         (let* ((prov-obj (alist-get 'provider item))
                (prov-name (cond
                            ((stringp prov-obj) prov-obj)
                            ((listp prov-obj) (or (alist-get 'name prov-obj) ""))
                            (t "")))
                (ide-obj (alist-get 'ide item))
                (ide-name (cond
                           ((stringp ide-obj) ide-obj)
                           ((listp ide-obj) (or (alist-get 'name ide-obj) "none"))
                           (t "none"))))
           (make-devsy-workspace
            :id (or (alist-get 'id item) (alist-get 'name item) "unknown")
            :status (or (alist-get 'status item)
                        (alist-get 'state item)
                        "Unknown")
            :provider prov-name
            :source (devsy-backend--extract-source (alist-get 'source item))
            :ide ide-name
            :folder (devsy-backend--extract-folder item)
            :last-used (or (alist-get 'lastUsed item)
                           (alist-get 'creationTimestamp item)
                           "")
            :backend backend
            :raw item)))
       parsed))))

(defun devsy-backend-parse-providers (backend json-text)
  "Parse JSON-TEXT into a list of `devsy-provider' structs for BACKEND."
  (let ((parsed (devsy-backend--safe-json-parse json-text)))
    (cond
     ;; Object map: { "ssh-prod": { config: ..., state: ..., default: true } }
     ((and (listp parsed) (consp (car parsed)) (symbolp (caar parsed)))
      (mapcar
       (lambda (entry)
         (let* ((key (symbol-name (car entry)))
                (val (cdr entry))
                (cfg (alist-get 'config val))
                (state (alist-get 'state val)))
           (make-devsy-provider
            :name (or (and (listp cfg) (alist-get 'name cfg)) key)
            :source (devsy-backend--extract-source (and (listp cfg) (alist-get 'source cfg)))
            :initialized (and (listp state) (alist-get 'initialized state))
            :default-p (and (alist-get 'default val) t)
            :backend backend
            :raw val)))
       parsed))
     ;; Array list fallback
     ((listp parsed)
      (mapcar
       (lambda (item)
         (make-devsy-provider
          :name (or (alist-get 'name item) "unknown")
          :source (devsy-backend--extract-source (alist-get 'source item))
          :initialized (alist-get 'initialized item)
          :default-p (and (alist-get 'default item) t)
          :backend backend
          :raw item))
       parsed))
     (t nil))))

(defun devsy-backend-parse-contexts (backend json-text)
  "Parse JSON-TEXT into a list of `devsy-context' structs for BACKEND."
  (let ((parsed (devsy-backend--safe-json-parse json-text)))
    (when (devsy-backend--json-array-p parsed)
      (mapcar
       (lambda (item)
         (make-devsy-context
          :name (or (alist-get 'name item) "default")
          :default-p (and (alist-get 'default item) t)
          :backend backend
          :raw item))
       parsed))))

(defun devsy-backend-parse-snapshots (backend json-text)
  "Parse JSON-TEXT into a list of `devsy-snapshot' structs for BACKEND."
  (let ((parsed (devsy-backend--safe-json-parse json-text)))
    (when (devsy-backend--json-array-p parsed)
      (mapcar
       (lambda (item)
         (make-devsy-snapshot
          :id (or (alist-get 'id item) (alist-get 'name item) "unknown")
          :workspace-id (or (alist-get 'workspaceId item)
                            (alist-get 'workspace item)
                            "")
          :provider (or (alist-get 'provider item) "")
          :created-at (or (alist-get 'createdAt item)
                          (alist-get 'timestamp item)
                          "")
          :message (or (alist-get 'message item) "")
          :backend backend
          :raw item))
       parsed))))

;;;; High-Level Backend Queries & Actions

(defvar devsy-backend--refreshing-backends (make-hash-table :test 'equal)
  "Tracks in-flight background workspace refresh processes per cache key.")

(defun devsy-backend-list-workspaces-cached (backend)
  "Return cached workspaces for BACKEND immediately without blocking.
Triggers a background async refresh when cache is missing or expired."
  (let* ((bk (or backend (devsy-backend-active)))
         (key (devsy-backend--cache-key bk))
         (cached (gethash key devsy-backend--workspace-cache))
         (now (float-time))
         (fresh (and cached (< (- now (car cached)) devsy-cache-ttl))))
    (unless (or fresh
                (gethash key devsy-backend--refreshing-backends)
                (not (devsy-backend-available-p bk)))
      (puthash key t devsy-backend--refreshing-backends)
      (devsy-backend-run-async-capture
       bk (devsy-backend-build-args bk 'workspace-list)
       (lambda (code stdout _stderr)
         (remhash key devsy-backend--refreshing-backends)
         (when (zerop code)
           (puthash key (cons (float-time)
                              (devsy-backend-parse-workspaces bk stdout))
                    devsy-backend--workspace-cache)))))
    (cdr cached)))

(defun devsy-backend-list-workspaces-async (backend callback)
  "Fetch workspaces for BACKEND asynchronously and pass list to CALLBACK."
  (let* ((bk (or backend (devsy-backend-active)))
         (key (devsy-backend--cache-key bk)))
    (if (not (devsy-backend-available-p bk))
        (funcall callback nil)
      (devsy-backend-run-async-capture
       bk (devsy-backend-build-args bk 'workspace-list)
       (lambda (code stdout _stderr)
         (let ((items (when (zerop code)
                        (devsy-backend-parse-workspaces bk stdout))))
           (when (zerop code)
             (puthash key (cons (float-time) items) devsy-backend--workspace-cache))
           (funcall callback items)))))))

(defun devsy-backend-list-workspaces (&optional backend use-cache)
  "List workspaces for BACKEND (defaults to `devsy-backend-active').
When USE-CACHE is non-nil, return cached results within `devsy-cache-ttl'."
  (let* ((bk (or backend (devsy-backend-active)))
         (key (devsy-backend--cache-key bk))
         (cached (and use-cache (gethash key devsy-backend--workspace-cache)))
         (now (float-time)))
    (if (and cached (< (- now (car cached)) devsy-cache-ttl))
        (cdr cached)
      (if (not (devsy-backend-available-p bk))
          nil
        (let* ((args (devsy-backend-build-args bk 'workspace-list))
               (out (devsy-backend-run-sync bk args t))
               (items (devsy-backend-parse-workspaces bk out)))
          (puthash key (cons now items) devsy-backend--workspace-cache)
          items)))))

(defun devsy-backend-list-providers (&optional backend)
  "List providers for BACKEND."
  (let ((bk (or backend (devsy-backend-active))))
    (when (devsy-backend-available-p bk)
      (let* ((args (devsy-backend-build-args bk 'provider-list))
             (out (devsy-backend-run-sync bk args t)))
        (devsy-backend-parse-providers bk out)))))

(defun devsy-backend-list-contexts (&optional backend)
  "List contexts for BACKEND."
  (let ((bk (or backend (devsy-backend-active))))
    (when (devsy-backend-available-p bk)
      (let* ((args (devsy-backend-build-args bk 'context-list))
             (out (devsy-backend-run-sync bk args t)))
        (devsy-backend-parse-contexts bk out)))))

(defun devsy-backend-list-snapshots (&optional backend)
  "List snapshots for BACKEND (only supported on `devsy')."
  (let ((bk (or backend (devsy-backend-active))))
    (when (and (devsy-backend-supports-p bk 'snapshot)
               (devsy-backend-available-p bk))
      (let* ((args (devsy-backend-build-args bk 'snapshot-list))
             (out (devsy-backend-run-sync bk args t)))
        (devsy-backend-parse-snapshots bk out)))))

(defun devsy-backend-use-provider (provider-name &optional backend)
  "Switch default provider to PROVIDER-NAME on BACKEND."
  (let ((bk (or backend (devsy-backend-active))))
    (devsy-backend-run-sync bk (devsy-backend-build-args bk 'provider-use provider-name))
    (devsy-backend-clear-cache)
    (message "Switched %s provider to %s" bk provider-name)))

(defun devsy-backend-use-context (context-name &optional backend)
  "Switch active context to CONTEXT-NAME on BACKEND."
  (let ((bk (or backend (devsy-backend-active))))
    (devsy-backend-run-sync bk (devsy-backend-build-args bk 'context-use context-name))
    (setq devsy-context-name context-name)
    (devsy-backend-clear-cache)
    (message "Switched %s context to %s" bk context-name)))

(defun devsy-backend-cleanup-workspace (workspace &optional remove-volumes snapshot-id)
  "Delete old WORKSPACE (with optional REMOVE-VOLUMES) and residual artifacts.
When SNAPSHOT-ID is non-nil and backend supports snapshots, also delete
the temporary migration snapshot.  Clears TRAMP connection caches."
  (let ((bk (devsy-workspace-backend workspace))
        (ws-id (devsy-workspace-id workspace)))
    (devsy-backend-run-sync
     bk (devsy-backend-build-args
         bk 'workspace-delete ws-id
         (list :force t :remove-volumes (and remove-volumes t)))
     t)
    (when (and snapshot-id (devsy-backend-supports-p bk 'snapshot))
      (devsy-backend-run-sync
       bk (devsy-backend-build-args bk 'snapshot-delete snapshot-id) t))
    (devsy-backend-clear-cache)
    t))

(defun devsy-backend-workspace-dirty-status (workspace)
  "Return trimmed `git status --porcelain' output for WORKSPACE, or nil if clean."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (folder (devsy-workspace-folder workspace))
         (dir (if (and folder (not (string-empty-p folder))) folder "/workspaces"))
         (cmd (format "cd %s && git status --porcelain" (shell-quote-argument dir)))
         (out (devsy-backend-run-sync
               bk (devsy-backend-build-args bk 'workspace-exec ws-id (list "sh" "-c" cmd)) t))
         (trimmed (and (stringp out) (string-trim out))))
    (when (and trimmed (not (string-empty-p trimmed)))
      trimmed)))

(defun devsy-backend-workspace-git-divergence (workspace)
  "Check WORKSPACE divergence against its git upstream.
Returns plist `(:ahead N :behind M)' or nil when no upstream is set."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (folder (devsy-workspace-folder workspace))
         (dir (if (and folder (not (string-empty-p folder))) folder "/workspaces"))
         (cmd (format "cd %s && git fetch -q && git rev-list --left-right --count HEAD...@{u}"
                      (shell-quote-argument dir)))
         (out (devsy-backend-run-sync
               bk (devsy-backend-build-args bk 'workspace-exec ws-id (list "sh" "-c" cmd)) t))
         (trimmed (and (stringp out) (string-trim out))))
    (when (and trimmed (string-match "\\`\\([0-9]+\\)[ \t]+\\([0-9]+\\)\\'" trimmed))
      (list :ahead (string-to-number (match-string 1 trimmed))
            :behind (string-to-number (match-string 2 trimmed))))))

(cl-defun devsy-backend-migrate-workspace (workspace target-provider
                                                     &key (strategy 'auto)
                                                     (source-action 'stop)
                                                     (remove-volumes nil)
                                                     (cleanup-snapshot nil)
                                                     (allow-dirty nil)
                                                     (on-behind 'abort)
                                                     new-id)
  "Migrate WORKSPACE from its current provider to TARGET-PROVIDER (A -> B).
STRATEGY can be:
- `auto': snapshot transfer on `devsy' with recreate fallback.
- `snapshot': create snapshot on A and restore on B (errors if no snapshot ID).
- `git-sync': run `git push' inside A, provision on B, then `git pull --rebase'.
- `recreate': re-provision source directly on B.
SOURCE-ACTION can be `keep', `stop', or `delete'.
When REMOVE-VOLUMES is non-nil and SOURCE-ACTION is `delete', pass
`--remove-volumes'.  When CLEANUP-SNAPSHOT is non-nil, delete the
temporary migration snapshot after restore.
Returns a plist `(:target-id ID :snapshot-id SNAP :strategy USED)'."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (source (devsy-workspace-source workspace))
         (folder (devsy-workspace-folder workspace))
         (target-id (or new-id (format "%s-%s" ws-id target-provider)))
         (use-snapshot (and (devsy-backend-supports-p bk 'snapshot)
                            (memq strategy '(auto snapshot))))
         (created-snap-id nil)
         (used-strategy strategy)
         (migrated nil))
    (cond
     ;; 1. Git Push -> Provision on B -> Git Pull sync workflow
     ((eq strategy 'git-sync)
      (when (string-empty-p source)
        (user-error "Workspace `%s' has no git source for git-sync migration" ws-id))
      (unless allow-dirty
        (when-let* ((dirty (devsy-backend-workspace-dirty-status workspace)))
          (user-error "Aborted git-sync: workspace `%s' has uncommitted changes:\n%s\nCommit first, use `snapshot' strategy, or explicitly confirm to continue"
                      ws-id dirty)))
      (let* ((dir (shell-quote-argument
                   (if (and folder (not (string-empty-p folder)))
                       folder "/workspaces")))
             (div (devsy-backend-workspace-git-divergence workspace))
             (behind (or (plist-get div :behind) 0))
             (ahead (or (plist-get div :ahead) 0))
             (temp-branch nil))
        (when (> behind 0)
          (pcase on-behind
            ('abort
             (user-error "Aborted git-sync: `%s' is behind upstream by %d commit(s) (ahead %d). Rebase, push to a temp branch, or use `snapshot'"
                         ws-id behind ahead))
            ('rebase
             (let ((rebase-cmd (format "cd %s && (git pull --rebase || (git rebase --abort; exit 1))" dir)))
               (devsy-backend-run-sync
                bk (devsy-backend-build-args bk 'workspace-exec ws-id (list "sh" "-c" rebase-cmd)))))
            ('branch
             (setq temp-branch (format "migrate/%s-%s" ws-id (format-time-string "%Y%m%d-%H%M%S"))))
            (_ (user-error "Unknown :on-behind policy: %S" on-behind))))
        (let ((push-cmd (if temp-branch
                            (format "cd %s && git push origin HEAD:refs/heads/%s"
                                    dir (shell-quote-argument temp-branch))
                          (format "cd %s && git push" dir))))
          (devsy-backend-run-sync
           bk (devsy-backend-build-args bk 'workspace-exec ws-id (list "sh" "-c" push-cmd))))
        (devsy-backend-run-sync
         bk (devsy-backend-build-args
             bk 'workspace-up source
             (list :provider target-provider :ide "none" :id target-id)))
        (let ((pull-cmd (if temp-branch
                            (format "cd %s && git fetch origin %s && git checkout -B %s origin/%s"
                                    dir
                                    (shell-quote-argument temp-branch)
                                    (shell-quote-argument temp-branch)
                                    (shell-quote-argument temp-branch))
                          (format "cd %s && git pull --rebase" dir))))
          (devsy-backend-run-sync
           bk (devsy-backend-build-args bk 'workspace-exec target-id (list "sh" "-c" pull-cmd)) t))
        (setq migrated t
              used-strategy (if temp-branch 'git-sync-branch 'git-sync))))
     ;; 2. Snapshot transfer workflow (devsy)
     (use-snapshot
      (let* ((snap-out (devsy-backend-run-sync
                        bk
                        (devsy-backend-build-args
                         bk 'snapshot-create ws-id
                         (format "migrate-to-%s" target-provider))
                        (eq strategy 'auto)))
             (snap-obj (devsy-backend--safe-json-parse snap-out))
             (snap-id (and (listp snap-obj)
                           (or (alist-get 'id snap-obj)
                               (alist-get 'ref snap-obj)
                               (alist-get 'name snap-obj)))))
        (if snap-id
            (progn
              (setq created-snap-id snap-id)
              (devsy-backend-run-sync
               bk
               (devsy-backend-build-args bk 'snapshot-restore snap-id target-provider new-id))
              (setq migrated t
                    used-strategy 'snapshot))
          (when (eq strategy 'snapshot)
            (user-error "Snapshot creation for `%s' did not return a snapshot ID" ws-id))))))
    ;; 3. Recreate fallback (devpod or auto fallback)
    (unless migrated
      (when (string-empty-p source)
        (user-error "Workspace `%s' has no source to recreate on provider `%s'"
                    ws-id target-provider))
      (devsy-backend-run-sync
       bk
       (devsy-backend-build-args
        bk 'workspace-up source
        (list :provider target-provider :ide "none" :id target-id)))
      (setq used-strategy 'recreate))
    ;; 4. Optional post-migration source & residual cleanup
    (pcase source-action
      ('stop
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'workspace-stop ws-id) t))
      ('delete
       (devsy-backend-cleanup-workspace
        workspace remove-volumes (and cleanup-snapshot created-snap-id)))
      ('keep
       (when (and cleanup-snapshot created-snap-id (devsy-backend-supports-p bk 'snapshot))
         (devsy-backend-run-sync
          bk (devsy-backend-build-args bk 'snapshot-delete created-snap-id) t))))
    (devsy-backend-clear-cache)
    (list :target-id target-id :snapshot-id created-snap-id :strategy used-strategy)))

(cl-defun devsy-backend-copy-workspace (workspace new-id
                                                  &key target-provider
                                                  (strategy 'auto)
                                                  (cleanup-snapshot nil)
                                                  (allow-dirty nil)
                                                  (on-behind 'abort))
  "Copy WORKSPACE into a new workspace NEW-ID without modifying the source.
TARGET-PROVIDER defaults to WORKSPACE's current provider (enabling
same-server cloning as well as cross-provider copying).
STRATEGY supports `auto', `snapshot', `git-sync', and `recreate'.
When CLEANUP-SNAPSHOT is non-nil, delete any temporary snapshot after
restore.  When ALLOW-DIRTY is nil, `git-sync' aborts on uncommitted
changes.  ON-BEHIND controls upstream divergence (`abort', `rebase', or
`branch').  The source workspace is always kept intact."
  (let ((dest-provider (or (and target-provider (not (string-empty-p target-provider))
                                target-provider)
                           (devsy-workspace-provider workspace))))
    (when (or (null new-id) (string-empty-p new-id))
      (user-error "New workspace ID cannot be empty"))
    (when (string= new-id (devsy-workspace-id workspace))
      (user-error "New workspace ID must differ from source `%s'" new-id))
    (devsy-backend-migrate-workspace
     workspace dest-provider
     :strategy strategy
     :source-action 'keep
     :cleanup-snapshot cleanup-snapshot
     :allow-dirty allow-dirty
     :on-behind on-behind
     :new-id new-id)))

(defun devsy-backend-run-async-chain (backend steps buffer-name on-done)
  "Run a sequential list of CLI STEPS asynchronously on BACKEND.
Each step is a plist `(:label STR :args LIST :allow-fail BOOL)'.
Streams live output to BUFFER-NAME without blocking Emacs.
Calls `(funcall ON-DONE OK LAST-STDOUT)' when finished."
  (let ((buf (get-buffer-create (or buffer-name (format "*%s-pipeline*" backend)))))
    (cl-labels
        ((run-next (remaining last-out)
           (if (null remaining)
               (progn
                 (devsy-backend-clear-cache)
                 (when on-done (funcall on-done t last-out)))
             (let* ((step (car remaining))
                    (label (or (plist-get step :label) "step"))
                    (args (plist-get step :args))
                    (allow-fail (plist-get step :allow-fail))
                    (exe (devsy-backend-executable backend))
                    (process-environment (devsy-auth-process-environment))
                    (cap-buf (generate-new-buffer " *devsy-step-cap*")))
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (let ((inhibit-read-only t))
                     (goto-char (point-max))
                     (insert (format "\n=== %s ===\n$ %s %s\n"
                                     label exe (mapconcat #'identity args " "))))))
               (condition-case err
                   (make-process
                    :name (format "devsy-step-%s" label)
                    :buffer cap-buf
                    :command (cons exe args)
                    :connection-type 'pipe
                    :noquery t
                    :filter
                    (lambda (proc chunk)
                      (when (buffer-live-p (process-buffer proc))
                        (with-current-buffer (process-buffer proc)
                          (goto-char (point-max))
                          (insert chunk)))
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (let ((inhibit-read-only t))
                            (goto-char (point-max))
                            (insert chunk)))))
                    :sentinel
                    (lambda (proc _event)
                      (when (memq (process-status proc) '(exit signal))
                        (let ((code (process-exit-status proc))
                              (out (if (buffer-live-p cap-buf)
                                       (with-current-buffer cap-buf (buffer-string))
                                     "")))
                          (when (buffer-live-p cap-buf) (kill-buffer cap-buf))
                          (if (or (zerop code) allow-fail)
                              (run-next (cdr remaining) out)
                            (when (buffer-live-p buf)
                              (with-current-buffer buf
                                (let ((inhibit-read-only t))
                                  (goto-char (point-max))
                                  (insert (format "\n[FAILED exit %d at step: %s]\n" code label)))))
                            (when on-done (funcall on-done nil out)))))))
                 (error
                  (when (buffer-live-p cap-buf) (kill-buffer cap-buf))
                  (when (buffer-live-p buf)
                    (with-current-buffer buf
                      (let ((inhibit-read-only t))
                        (goto-char (point-max))
                        (insert (format "\n[SPAWN ERROR at step %s: %s]\n"
                                        label (error-message-string err))))))
                  (when on-done (funcall on-done nil ""))))))))
      (run-next steps ""))))

(defun devsy-backend-cleanup-workspace-async (workspace &optional remove-volumes snapshot-id callback)
  "Asynchronously delete old WORKSPACE, volumes, and optional SNAPSHOT-ID."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (steps
          (delq nil
                (list
                 (list :label (format "delete %s" ws-id)
                       :args (devsy-backend-build-args
                              bk 'workspace-delete ws-id
                              (list :force t :remove-volumes (and remove-volumes t)))
                       :allow-fail t)
                 (when (and snapshot-id (devsy-backend-supports-p bk 'snapshot))
                   (list :label (format "delete snapshot %s" snapshot-id)
                         :args (devsy-backend-build-args bk 'snapshot-delete snapshot-id)
                         :allow-fail t))))))
    (devsy-backend-run-async-chain
     bk steps (format "*devsy-cleanup:%s*" ws-id)
     (lambda (ok _out)
       (when callback (funcall callback ok))))))

(defvar devsy-backend--active-ops (make-hash-table :test 'equal)
  "Map from workspace ID to active exclusive operation label, or nil.")

(defun devsy-backend--acquire-op (ws-id label)
  "Mark WS-ID as running exclusive operation LABEL, or error if busy."
  (when-let* ((cur (gethash ws-id devsy-backend--active-ops)))
    (user-error "Workspace `%s' already has an active operation: %s" ws-id cur))
  (puthash ws-id label devsy-backend--active-ops))

(defun devsy-backend--release-op (ws-id)
  "Clear active exclusive operation marker for WS-ID."
  (remhash ws-id devsy-backend--active-ops))

(cl-defun devsy-backend-migrate-workspace-async (workspace target-provider
                                                           &key (strategy 'auto)
                                                           (on-behind 'abort)
                                                           new-id
                                                           callback)
  "Asynchronously migrate WORKSPACE to TARGET-PROVIDER without freezing Emacs.
Streams live progress to `*devsy-migrate:<ws>-><target>*'.  Allows parallel
operations on different workspaces while guarding against conflicting
operations on the same workspace."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (source (devsy-workspace-source workspace))
         (folder (devsy-workspace-folder workspace))
         (dir (shell-quote-argument
               (if (and folder (not (string-empty-p folder))) folder "/workspaces")))
         (target-id (or new-id (format "%s-%s" ws-id target-provider)))
         (buf-name (format "*devsy-migrate:%s->%s*" ws-id target-provider))
         (use-snapshot (and (devsy-backend-supports-p bk 'snapshot)
                            (memq strategy '(auto snapshot))))
         (finish (lambda (ok res)
                   (devsy-backend--release-op ws-id)
                   (when callback (funcall callback ok res)))))
    (when (and (memq strategy '(git-sync recreate)) (string-empty-p source))
      (user-error "Workspace `%s' has no source for %s migration" ws-id strategy))
    (devsy-backend--acquire-op ws-id (format "migrate->%s" target-provider))
    (pop-to-buffer (get-buffer-create buf-name))
    (cond
     ;; 1. Git-sync async pipeline
     ((eq strategy 'git-sync)
      (let* ((temp-branch (when (eq on-behind 'branch)
                            (format "migrate/%s-%s" ws-id (format-time-string "%Y%m%d-%H%M%S"))))
             (steps
              (delq nil
                    (list
                     (when (eq on-behind 'rebase)
                       (list :label "git pull --rebase"
                             :args (devsy-backend-build-args
                                    bk 'workspace-exec ws-id
                                    (list "sh" "-c"
                                          (format "cd %s && (git pull --rebase || (git rebase --abort; exit 1))" dir)))))
                     (list :label (if temp-branch (format "git push %s" temp-branch) "git push")
                           :args (devsy-backend-build-args
                                  bk 'workspace-exec ws-id
                                  (list "sh" "-c"
                                        (if temp-branch
                                            (format "cd %s && git push origin HEAD:refs/heads/%s"
                                                    dir (shell-quote-argument temp-branch))
                                          (format "cd %s && git push" dir)))))
                     (list :label (format "workspace up on %s" target-provider)
                           :args (devsy-backend-build-args
                                  bk 'workspace-up source
                                  (list :provider target-provider :ide "none" :id target-id)))
                     (list :label (if temp-branch "checkout migrated branch" "git pull --rebase on target")
                           :args (devsy-backend-build-args
                                  bk 'workspace-exec target-id
                                  (list "sh" "-c"
                                        (if temp-branch
                                            (format "cd %s && git fetch origin %s && git checkout -B %s origin/%s"
                                                    dir (shell-quote-argument temp-branch)
                                                    (shell-quote-argument temp-branch)
                                                    (shell-quote-argument temp-branch))
                                          (format "cd %s && git pull --rebase" dir))))
                           :allow-fail t)))))
        (devsy-backend-run-async-chain
         bk steps buf-name
         (lambda (ok _out)
           (funcall finish ok
                    (list :target-id target-id
                          :snapshot-id nil
                          :strategy (if temp-branch 'git-sync-branch 'git-sync)))))))
     ;; 2. Snapshot async pipeline (with recreate fallback on `auto')
     (use-snapshot
      (devsy-backend-run-async-chain
       bk (list (list :label (format "snapshot create %s" ws-id)
                      :args (devsy-backend-build-args
                             bk 'snapshot-create ws-id (format "migrate-to-%s" target-provider))
                      :allow-fail (eq strategy 'auto)))
       buf-name
       (lambda (ok out)
         (let* ((snap-obj (and ok (devsy-backend--safe-json-parse out)))
                (snap-id (and (listp snap-obj)
                              (or (alist-get 'id snap-obj)
                                  (alist-get 'ref snap-obj)
                                  (alist-get 'name snap-obj)))))
           (cond
            (snap-id
             (devsy-backend-run-async-chain
              bk (list (list :label (format "snapshot restore -> %s" target-provider)
                             :args (devsy-backend-build-args
                                    bk 'snapshot-restore snap-id target-provider new-id)))
              buf-name
              (lambda (ok2 _out2)
                (funcall finish ok2
                         (list :target-id target-id
                               :snapshot-id snap-id
                               :strategy 'snapshot)))))
            ((eq strategy 'snapshot)
             (message "Snapshot migration failed: no snapshot ID returned for `%s'" ws-id)
             (funcall finish nil nil))
            ((string-empty-p source)
             (message "Auto migration fallback failed: workspace `%s' has no source to recreate" ws-id)
             (funcall finish nil nil))
            (t
             ;; Auto fallback to recreate on target-provider
             (devsy-backend-run-async-chain
              bk (list (list :label (format "workspace up on %s (fallback)" target-provider)
                             :args (devsy-backend-build-args
                                    bk 'workspace-up source
                                    (list :provider target-provider :ide "none" :id target-id))))
              buf-name
              (lambda (ok2 _out2)
                (funcall finish ok2
                         (list :target-id target-id
                               :snapshot-id nil
                               :strategy 'recreate))))))))))
     ;; 3. Direct recreate async pipeline
     (t
      (devsy-backend-run-async-chain
       bk (list (list :label (format "workspace up on %s" target-provider)
                      :args (devsy-backend-build-args
                             bk 'workspace-up source
                             (list :provider target-provider :ide "none" :id target-id))))
       buf-name
       (lambda (ok _out)
         (funcall finish ok
                  (list :target-id target-id
                        :snapshot-id nil
                        :strategy 'recreate))))))))

(cl-defun devsy-backend-copy-workspace-async (workspace new-id
                                                        &key target-provider
                                                        (strategy 'auto)
                                                        (cleanup-snapshot nil)
                                                        (on-behind 'abort)
                                                        callback)
  "Asynchronously copy WORKSPACE into NEW-ID without freezing Emacs."
  (let ((dest-provider (or (and target-provider (not (string-empty-p target-provider))
                                target-provider)
                           (devsy-workspace-provider workspace))))
    (when (or (null new-id) (string-empty-p new-id))
      (user-error "New workspace ID cannot be empty"))
    (when (string= new-id (devsy-workspace-id workspace))
      (user-error "New workspace ID must differ from source `%s'" new-id))
    (devsy-backend-migrate-workspace-async
     workspace dest-provider
     :strategy strategy
     :on-behind on-behind
     :new-id new-id
     :callback
     (lambda (ok res)
       (let ((snap-id (and ok cleanup-snapshot (plist-get res :snapshot-id))))
         (when (and snap-id (devsy-backend-supports-p (devsy-workspace-backend workspace) 'snapshot))
           (devsy-backend-run-async
            (devsy-workspace-backend workspace)
            (devsy-backend-build-args (devsy-workspace-backend workspace) 'snapshot-delete snap-id)))
         (when callback (funcall callback ok res)))))))

(provide 'devsy-backend)
;;; devsy-backend.el ends here
