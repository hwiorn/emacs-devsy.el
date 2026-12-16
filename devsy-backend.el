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

(defvar devsy-backend--workspace-cache (make-hash-table :test 'eq)
  "Cache mapping backend symbol to `(TIMESTAMP . WORKSPACES)'.")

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

;;;; Process Execution

(defun devsy-backend-run-sync (backend args &optional allow-fail)
  "Run BACKEND CLI synchronously with ARGS and return stdout string.
If ALLOW-FAIL is nil and the process exits non-zero, signal a `user-error'."
  (let* ((exe (devsy-backend-executable backend))
         (stderr-file (make-temp-file "devsy-stderr-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process exe nil (list t stderr-file) nil args)))
            (if (and (integerp status) (zerop status))
                (buffer-string)
              (let ((err (string-trim
                          (with-temp-buffer
                            (insert-file-contents stderr-file)
                            (buffer-string)))))
                (if allow-fail
                    nil
                  (user-error "%s failed (exit %s): %s"
                              exe status
                              (if (string-empty-p err)
                                  (string-trim (buffer-string))
                                err)))))))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file)))))

(defun devsy-backend-run-async (backend args &optional buffer-name callback)
  "Run BACKEND CLI asynchronously with ARGS in BUFFER-NAME.
When CALLBACK is non-nil, invoke `(funcall CALLBACK exit-status buffer)'
after the process finishes."
  (let* ((exe (devsy-backend-executable backend))
         (buf (get-buffer-create (or buffer-name (format "*%s-output*" backend)))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (unless (bobp) (insert "\n"))
        (insert (format "$ %s %s\n" exe (mapconcat #'identity args " ")))))
    (let ((proc (apply #'start-process (format "devsy-%s" backend) buf exe args)))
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

(defun devsy-backend-list-workspaces (&optional backend use-cache)
  "List workspaces for BACKEND (defaults to `devsy-backend-active').
When USE-CACHE is non-nil, return cached results within `devsy-cache-ttl'."
  (let* ((bk (or backend (devsy-backend-active)))
         (cached (and use-cache (gethash bk devsy-backend--workspace-cache)))
         (now (float-time)))
    (if (and cached (< (- now (car cached)) devsy-cache-ttl))
        (cdr cached)
      (if (not (devsy-backend-available-p bk))
          nil
        (let* ((args (devsy-backend-build-args bk 'workspace-list))
               (out (devsy-backend-run-sync bk args t))
               (items (devsy-backend-parse-workspaces bk out)))
          (puthash bk (cons now items) devsy-backend--workspace-cache)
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

(cl-defun devsy-backend-migrate-workspace (workspace target-provider
                                                     &key (strategy 'auto)
                                                     (source-action 'stop)
                                                     new-id)
  "Migrate WORKSPACE from its current provider to TARGET-PROVIDER (A -> B).
STRATEGY can be `auto', `snapshot', or `recreate'.
SOURCE-ACTION can be `keep', `stop', or `delete'.
Optional NEW-ID overrides the workspace ID on TARGET-PROVIDER."
  (let* ((bk (devsy-workspace-backend workspace))
         (ws-id (devsy-workspace-id workspace))
         (source (devsy-workspace-source workspace))
         (use-snapshot (and (devsy-backend-supports-p bk 'snapshot)
                            (memq strategy '(auto snapshot))))
         (migrated nil))
    (when use-snapshot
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
              (devsy-backend-run-sync
               bk
               (devsy-backend-build-args bk 'snapshot-restore snap-id target-provider new-id))
              (setq migrated t))
          (when (eq strategy 'snapshot)
            (user-error "Snapshot creation for `%s' did not return a snapshot ID" ws-id)))))
    (unless migrated
      (when (string-empty-p source)
        (user-error "Workspace `%s' has no source to recreate on provider `%s'"
                    ws-id target-provider))
      (devsy-backend-run-sync
       bk
       (devsy-backend-build-args
        bk 'workspace-up source
        (list :provider target-provider
              :ide "none"
              :id (or new-id (format "%s-%s" ws-id target-provider))))))
    (pcase source-action
      ('stop
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'workspace-stop ws-id) t))
      ('delete
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'workspace-delete ws-id '(:force t)) t))
      ('keep nil))
    (devsy-backend-clear-cache)
    t))

(provide 'devsy-backend)
;;; devsy-backend.el ends here
