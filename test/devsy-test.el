;;; devsy-test.el --- ERT tests for emacs-devsy.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>

;;; Commentary:
;; Unit and integration tests for devsy-backend, devsy-tramp, devsy-ui,
;; devsy-integrations, and devsy entrypoints.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tramp)

(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'devsy)

;;;; Fixtures

(defconst devsy-test--devsy-workspaces-json
  "[{\"id\":\"api-server\",\"status\":\"Running\",\"provider\":{\"name\":\"ssh-prod-a\"},\"source\":{\"gitRepository\":\"https://github.com/hwiorn/api\"},\"ide\":{\"name\":\"none\"},\"workspaceFolder\":\"/workspaces/api\",\"lastUsed\":\"2026-12-16T09:00:00Z\"},{\"id\":\"old-exp\",\"status\":\"Stopped\",\"provider\":{\"name\":\"ssh-prod-a\"},\"source\":{\"localFolder\":\"/Users/tim/src/old-exp\"},\"ide\":{\"name\":\"none\"},\"workspaceFolder\":\"/workspaces/old-exp\",\"lastUsed\":\"2026-12-01T09:00:00Z\"}]"
  "Sample JSON output from `devsy workspace list --result-format json'.")

(defconst devsy-test--devpod-workspaces-json
  "[{\"id\":\"legacy-app\",\"provider\":{\"name\":\"docker\"},\"source\":{\"localFolder\":\"/Users/tim/src/legacy\"},\"ide\":{\"name\":\"none\"},\"lastUsed\":\"2026-11-20T09:00:00Z\"}]"
  "Sample JSON output from `devpod list --output json'.")

(defconst devsy-test--devsy-providers-json
  "{\"ssh-prod-a\":{\"config\":{\"name\":\"ssh-prod-a\",\"source\":{\"raw\":\"devsy-org/devsy-provider-ssh\"}},\"state\":{\"initialized\":true},\"default\":true},\"ssh-gpu-b\":{\"config\":{\"name\":\"ssh-gpu-b\",\"source\":{\"raw\":\"devsy-org/devsy-provider-ssh\"}},\"state\":{\"initialized\":true},\"default\":false}}"
  "Sample JSON output from `devsy provider list --result-format json'.")

(defconst devsy-test--devsy-contexts-json
  "[{\"name\":\"default\",\"default\":true},{\"name\":\"staging\",\"default\":false}]"
  "Sample JSON output from `devsy context list --result-format json'.")

(defconst devsy-test--devsy-snapshots-json
  "[{\"id\":\"snap-001\",\"workspaceId\":\"api-server\",\"provider\":\"ssh-prod-a\",\"createdAt\":\"2026-12-16T08:00:00Z\",\"message\":\"pre-migrate\"}]"
  "Sample JSON output from `devsy snapshot list --result-format json'.")

;;;; Backend Parsing & Command Construction Tests

(ert-deftest devsy-test-parse-devsy-workspaces ()
  "Verify parsing of devsy JSON workspace list."
  (let* ((workspaces (devsy-backend-parse-workspaces 'devsy devsy-test--devsy-workspaces-json))
         (first (car workspaces))
         (second (cadr workspaces)))
    (should (= (length workspaces) 2))
    (should (equal (devsy-workspace-id first) "api-server"))
    (should (equal (devsy-workspace-status first) "Running"))
    (should (equal (devsy-workspace-provider first) "ssh-prod-a"))
    (should (equal (devsy-workspace-source first) "https://github.com/hwiorn/api"))
    (should (equal (devsy-workspace-folder first) "/workspaces/api"))
    (should (eq (devsy-workspace-backend first) 'devsy))
    (should (equal (devsy-workspace-id second) "old-exp"))
    (should (equal (devsy-workspace-status second) "Stopped"))))

(ert-deftest devsy-test-parse-devpod-workspaces ()
  "Verify parsing of legacy devpod JSON workspace list."
  (let* ((workspaces (devsy-backend-parse-workspaces 'devpod devsy-test--devpod-workspaces-json))
         (ws (car workspaces)))
    (should (= (length workspaces) 1))
    (should (equal (devsy-workspace-id ws) "legacy-app"))
    (should (equal (devsy-workspace-provider ws) "docker"))
    (should (equal (devsy-workspace-source ws) "/Users/tim/src/legacy"))
    (should (eq (devsy-workspace-backend ws) 'devpod))))

(ert-deftest devsy-test-parse-providers-contexts-snapshots ()
  "Verify parsing of providers, contexts, and snapshots JSON."
  (let ((providers (devsy-backend-parse-providers 'devsy devsy-test--devsy-providers-json))
        (contexts (devsy-backend-parse-contexts 'devsy devsy-test--devsy-contexts-json))
        (snapshots (devsy-backend-parse-snapshots 'devsy devsy-test--devsy-snapshots-json)))
    (should (= (length providers) 2))
    (should (cl-some (lambda (p) (and (equal (devsy-provider-name p) "ssh-prod-a")
                                      (devsy-provider-default-p p)))
                     providers))
    (should (= (length contexts) 2))
    (should (cl-some (lambda (c) (and (equal (devsy-context-name c) "default")
                                      (devsy-context-default-p c)))
                     contexts))
    (should (= (length snapshots) 1))
    (should (equal (devsy-snapshot-id (car snapshots)) "snap-001"))))

(ert-deftest devsy-test-build-cli-args-devsy-vs-devpod ()
  "Verify CLI command builders differ properly for devsy vs devpod."
  (let ((devsy-context-name "prod")
        (devsy-provider-name nil))
    (should (equal (devsy-backend-build-args 'devsy 'workspace-list)
                   '("--context" "prod" "workspace" "list" "--result-format" "json" "--no-status")))
    (should (equal (devsy-backend-build-args 'devpod 'workspace-list)
                   '("--context" "prod" "list" "--output" "json")))
    (should (equal (devsy-backend-build-args 'devsy 'workspace-delete "old-exp" '(:force t :remove-volumes t))
                   '("--context" "prod" "workspace" "delete" "old-exp" "--force" "--remove-volumes")))
    (should (equal (devsy-backend-build-args 'devpod 'workspace-delete "legacy-app" '(:force t))
                   '("--context" "prod" "delete" "legacy-app" "--force")))))

;;;; TRAMP & RPC Bridge Tests

(ert-deftest devsy-test-tramp-ssh-alias-and-path-building ()
  "Verify TRAMP path resolution across auto, rpc, ssh, and method transports."
  (let ((ws-devsy (make-devsy-workspace :id "api-server" :backend 'devsy :folder "/workspaces/api"))
        (ws-devpod (make-devsy-workspace :id "legacy-app" :backend 'devpod :folder "/workspaces/legacy")))
    ;; SSH host aliases
    (should (equal (devsy-tramp-ssh-host ws-devsy) "api-server.devsy"))
    (should (equal (devsy-tramp-ssh-host ws-devpod) "legacy-app.devpod"))
    ;; Explicit transports
    (should (equal (devsy-tramp-make-path ws-devsy nil 'ssh)
                   "/ssh:api-server.devsy:/workspaces/api"))
    (should (equal (devsy-tramp-make-path ws-devsy nil 'rpc)
                   "/rpc:api-server.devsy:/workspaces/api"))
    (should (equal (devsy-tramp-make-path ws-devsy nil 'method)
                   "/devsy:api-server:/workspaces/api"))
    (should (equal (devsy-tramp-make-path ws-devpod nil 'method)
                   "/devpod:legacy-app:/workspaces/legacy"))
    (should (equal (devsy-tramp-make-path ws-devpod "/app" 'rpc)
                   "/rpc:legacy-app.devpod:/app"))
    ;; Auto transport prefers rpc when tramp-rpc is available, else method
    (cl-letf (((symbol-function 'devsy-tramp-rpc-available-p) (lambda () t)))
      (should (equal (devsy-tramp-make-path ws-devsy nil 'auto)
                     "/rpc:api-server.devsy:/workspaces/api")))
    (cl-letf (((symbol-function 'devsy-tramp-rpc-available-p) (lambda () nil)))
      (should (equal (devsy-tramp-make-path ws-devsy nil 'auto)
                     "/devsy:api-server:/workspaces/api")))))

(ert-deftest devsy-test-tramp-methods-and-completion-registration ()
  "Verify custom TRAMP methods and completion functions for devsy, devpod, ssh, rpc."
  (devsy-tramp-enable)
  (should (assoc "devsy" tramp-methods))
  (should (assoc "devpod" tramp-methods))
  ;; Completion helpers return expected host candidates without blocking
  (cl-letf (((symbol-function 'devsy-backend-list-workspaces-cached)
             (lambda (backend)
               (pcase backend
                 ('devsy (devsy-backend-parse-workspaces 'devsy devsy-test--devsy-workspaces-json))
                 ('devpod (devsy-backend-parse-workspaces 'devpod devsy-test--devpod-workspaces-json))))))
    (should (equal (devsy-tramp--complete-devsy-workspaces)
                   '((nil "api-server") (nil "old-exp"))))
    (should (equal (devsy-tramp--complete-devpod-workspaces)
                   '((nil "legacy-app"))))
    (let ((ssh-hosts (devsy-tramp--complete-ssh-domain-hosts)))
      (should (member '(nil "api-server.devsy") ssh-hosts))
      (should (member '(nil "old-exp.devsy") ssh-hosts))
      (should (member '(nil "legacy-app.devpod") ssh-hosts)))))

(ert-deftest devsy-test-tramp-rpc-bridge-rewrite ()
  "Verify /devsy: and /devpod: paths bridge cleanly to /rpc: when RPC is enabled."
  (cl-letf (((symbol-function 'devsy-tramp-rpc-available-p) (lambda () t)))
    (let ((devsy-tramp-bridge-to-rpc t))
      (should (equal (devsy-tramp-resolve-path "/devsy:api-server:/workspaces/api")
                     "/rpc:api-server.devsy:/workspaces/api"))
      (should (equal (devsy-tramp-resolve-path "/devpod:legacy-app:/workspaces/legacy")
                     "/rpc:legacy-app.devpod:/workspaces/legacy"))))
  (cl-letf (((symbol-function 'devsy-tramp-rpc-available-p) (lambda () nil)))
    (let ((devsy-tramp-bridge-to-rpc t))
      (should (equal (devsy-tramp-resolve-path "/devsy:api-server:/workspaces/api")
                     "/devsy:api-server:/workspaces/api")))))

;;;; Remote Migration (A -> B) & Cleanup Tests

(ert-deftest devsy-test-migrate-workspace-snapshot-and-recreate ()
  "Verify A->B workspace migration uses snapshot on devsy and recreate fallback on devpod."
  (let ((executed-commands '()))
    (cl-letf (((symbol-function 'devsy-backend-run-sync)
               (lambda (backend args &optional _allow-fail)
                 (push (cons backend args) executed-commands)
                 "{\"id\":\"snap-new\",\"status\":\"ok\"}")))
      ;; devsy snapshot strategy
      (let ((ws (make-devsy-workspace :id "api-server"
                                      :backend 'devsy
                                      :provider "ssh-prod-a"
                                      :source "https://github.com/hwiorn/api")))
        (devsy-backend-migrate-workspace ws "ssh-gpu-b"
                                         :strategy 'snapshot
                                         :source-action 'stop)
        (let ((cmds (nreverse executed-commands)))
          (should (cl-some (lambda (c) (member "snapshot" (cdr c))) cmds))
          (should (cl-some (lambda (c) (and (member "restore" (cdr c))
                                            (member "ssh-gpu-b" (cdr c))))
                           cmds))
          (should (cl-some (lambda (c) (and (member "stop" (cdr c))
                                            (member "api-server" (cdr c))))
                           cmds))))
      ;; devpod recreate fallback
      (setq executed-commands nil)
      (let ((ws (make-devsy-workspace :id "legacy-app"
                                      :backend 'devpod
                                      :provider "docker"
                                      :source "/Users/tim/src/legacy")))
        (devsy-backend-migrate-workspace ws "ssh-gpu-b"
                                         :strategy 'auto
                                         :source-action 'delete)
        (let ((cmds (nreverse executed-commands)))
          (should (cl-some (lambda (c) (and (eq (car c) 'devpod)
                                            (member "up" (cdr c))
                                            (member "ssh-gpu-b" (cdr c))))
                           cmds))
          (should (cl-some (lambda (c) (and (eq (car c) 'devpod)
                                            (member "delete" (cdr c))
                                            (member "legacy-app" (cdr c))))
                           cmds)))))))

;;;; UI Dashboard, Command Bar & Marking Tests

(ert-deftest devsy-test-ui-dashboard-and-command-bar-toggle ()
  "Verify *devsy* dashboard rendering, marking, and command bar auto-hide with transient."
  (cl-letf (((symbol-function 'devsy-backend-list-workspaces)
             (lambda (&rest _)
               (devsy-backend-parse-workspaces 'devsy devsy-test--devsy-workspaces-json)))
            ((symbol-function 'devsy-backend-list-providers)
             (lambda (&rest _)
               (devsy-backend-parse-providers 'devsy devsy-test--devsy-providers-json)))
            ((symbol-function 'devsy-backend-list-contexts)
             (lambda (&rest _)
               (devsy-backend-parse-contexts 'devsy devsy-test--devsy-contexts-json))))
    (let ((buf (devsy-ui--ensure-buffer)))
      (unwind-protect
          (with-current-buffer buf
            (devsy-ui-refresh)
            ;; Header line is active and contains command bar when transient is NOT open
            (let ((devsy-show-command-bar t)
                  (devsy-ui--transient-open-p nil))
              (devsy-ui--update-header-line)
              (should (stringp header-line-format))
              (should (string-match-p "Workspaces" header-line-format))
              (should (string-match-p "\\?:Menu" header-line-format)))
            ;; Command bar hides automatically when transient is open
            (let ((devsy-show-command-bar t)
                  (devsy-ui--transient-open-p t))
              (devsy-ui--update-header-line)
              (should (stringp header-line-format))
              (should-not (string-match-p "\\?:Menu" header-line-format)))
            ;; Marking & flagging stopped workspaces for cleanup
            (devsy-ui-flag-stopped-workspaces)
            (should (equal (devsy-ui--flagged-ids ?D) '("old-exp")))
            (devsy-ui-unmark-all)
            (should (null (devsy-ui--flagged-ids ?D))))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

;;;; Completion Metadata (Consult / Embark / Marginalia) Tests

(ert-deftest devsy-test-completion-metadata-category ()
  "Verify completion table exposes devsy-workspace category and annotation function."
  (let* ((workspaces (devsy-backend-parse-workspaces 'devsy devsy-test--devsy-workspaces-json))
         (table (devsy-integrations--workspace-completion-table workspaces))
         (meta (funcall table "" nil 'metadata)))
    (should (eq (car meta) 'metadata))
    (should (eq (alist-get 'category (cdr meta)) 'devsy-workspace))
    (should (functionp (alist-get 'annotation-function (cdr meta))))
    (let ((ann (funcall (alist-get 'annotation-function (cdr meta)) "api-server")))
      (should (string-match-p "Running" ann))
      (should (string-match-p "ssh-prod-a" ann)))))

;;;; Regression & devcontainer.json Tests

(ert-deftest devsy-test-embark-actions-are-interactive ()
  "Verify all Embark action functions are interactive commands."
  (dolist (fn '(devsy-embark-open
                devsy-embark-open-rpc
                devsy-embark-open-ssh
                devsy-embark-open-project
                devsy-embark-shell
                devsy-embark-copy-path
                devsy-embark-stop
                devsy-embark-delete
                devsy-embark-migrate
                devsy-embark-copy-workspace
                devsy-embark-use-provider))
    (should (commandp fn))))

(ert-deftest devsy-test-json-object-guard-and-provider-arg ()
  "Verify non-array JSON returns nil and `devsy-provider-name' is forwarded."
  (should (null (devsy-backend-parse-workspaces 'devsy "{\"error\":\"none\"}")))
  (should (null (devsy-backend-parse-contexts 'devsy "{\"error\":\"none\"}")))
  (should (null (devsy-backend-parse-snapshots 'devsy "{\"error\":\"none\"}")))
  (let ((devsy-context-name nil)
        (devsy-provider-name "ssh-prod-a"))
    (should (member "--provider" (devsy-backend-build-args 'devsy 'workspace-list)))
    (should (member "ssh-prod-a" (devsy-backend-build-args 'devsy 'workspace-list)))))

(ert-deftest devsy-test-explicit-snapshot-strategy-errors-on-missing-id ()
  "Verify explicit `snapshot' migration signals an error when no snapshot ID is returned."
  (cl-letf (((symbol-function 'devsy-backend-run-sync)
             (lambda (&rest _) "{}")))
    (let ((ws (make-devsy-workspace :id "api-server" :backend 'devsy :source "https://example.com/repo")))
      (should-error
       (devsy-backend-migrate-workspace ws "ssh-gpu-b" :strategy 'snapshot)
       :type 'user-error))))

(ert-deftest devsy-test-execute-marked-preserves-marks-on-decline ()
  "Verify declining deletion confirmation leaves marks intact."
  (cl-letf (((symbol-function 'devsy-backend-list-workspaces)
             (lambda (&rest _)
               (devsy-backend-parse-workspaces 'devsy devsy-test--devsy-workspaces-json)))
            ((symbol-function 'devsy-backend-list-providers) (lambda (&rest _) nil))
            ((symbol-function 'devsy-backend-list-contexts) (lambda (&rest _) nil))
            ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
    (let ((buf (devsy-ui--ensure-buffer)))
      (unwind-protect
          (with-current-buffer buf
            (devsy-ui-refresh)
            (devsy-ui-flag-stopped-workspaces)
            (should (equal (devsy-ui--flagged-ids ?D) '("old-exp")))
            (devsy-ui-execute-marked)
            (should (equal (devsy-ui--flagged-ids ?D) '("old-exp"))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest devsy-test-devcontainer-json-management ()
  "Verify init, round-trip preservation of `{}' and `[]', and config edits."
  (let ((tmp (make-temp-file "devsy-dc-" t)))
    (unwind-protect
        (let ((file (devsy-devcontainer-init tmp "my-svc" "mcr.microsoft.com/devcontainers/go:1")))
          (should (file-exists-p file))
          (should (equal (devsy-devcontainer-find-file tmp) file))
          ;; Round-trip edit must NOT corrupt empty {} or [] into null
          (devsy-devcontainer-set-field file 'remoteUser "dev")
          (let ((raw (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should-not (string-match-p ": null" raw)))
          (devsy-devcontainer-set-field file 'postCreateCommand "go mod download")
          (devsy-devcontainer-add-port file 8080)
          (devsy-devcontainer-add-env file "APP_ENV" "dev")
          (devsy-devcontainer-add-feature file "ghcr.io/devcontainers/features/node:1")
          ;; Feature empty options object {} must remain {} (not null)
          (let ((raw (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should-not (string-match-p ": null" raw)))
          (let ((cfg (devsy-devcontainer-read file)))
            (should (equal (gethash "name" cfg) "my-svc"))
            (should (equal (gethash "remoteUser" cfg) "dev"))
            (should (equal (gethash "postCreateCommand" cfg) "go mod download"))
            (should (member 8080 (append (gethash "forwardPorts" cfg) nil)))
            (should (equal (gethash "APP_ENV" (gethash "remoteEnv" cfg)) "dev"))
            (should (hash-table-p
                     (gethash "ghcr.io/devcontainers/features/node:1"
                              (gethash "features" cfg))))))
      (delete-directory tmp t))))

(ert-deftest devsy-test-git-sync-migration-and-residual-cleanup ()
  "Verify git-sync (push -> up -> pull) migration and residual cleanup."
  (let ((cmds '()))
    (cl-letf (((symbol-function 'devsy-backend-run-sync)
               (lambda (backend args &optional _allow _timeout)
                 (push (cons backend args) cmds)
                 (if (cl-some (lambda (a) (string-match-p "git status" a)) args)
                     ""
                   "{\"status\":\"ok\"}"))))
      (let* ((ws (make-devsy-workspace :id "api-server"
                                       :backend 'devsy
                                       :provider "ssh-prod-a"
                                       :source "https://github.com/hwiorn/api"
                                       :folder "/workspaces/api"))
             (res (devsy-backend-migrate-workspace ws "ssh-gpu-b"
                                                   :strategy 'git-sync
                                                   :source-action 'keep)))
        (should (eq (plist-get res :strategy) 'git-sync))
        (let ((ordered (nreverse cmds)))
          (should (cl-some (lambda (c) (and (member "exec" (cdr c))
                                            (cl-some (lambda (a) (string-match-p "git push" a)) (cdr c))))
                           ordered))
          (should (cl-some (lambda (c) (and (member "up" (cdr c))
                                            (member "ssh-gpu-b" (cdr c))))
                           ordered))
          (should (cl-some (lambda (c) (and (member "exec" (cdr c))
                                            (cl-some (lambda (a) (string-match-p "git pull" a)) (cdr c))))
                           ordered)))
        ;; Residual cleanup deletes workspace (--remove-volumes) + temp snapshot
        (setq cmds nil)
        (devsy-backend-cleanup-workspace ws t "snap-tmp-1")
        (let ((ordered (nreverse cmds)))
          (should (cl-some (lambda (c) (and (member "delete" (cdr c))
                                            (member "--remove-volumes" (cdr c))))
                           ordered))
          (should (cl-some (lambda (c) (and (member "snapshot" (cdr c))
                                            (member "snap-tmp-1" (cdr c))))
                           ordered)))))))

(ert-deftest devsy-test-sync-timeout-prevents-freeze ()
  "Verify `devsy-backend-run-sync' aborts stalled commands after timeout."
  (let ((devsy-executable "sleep")
        (start (float-time)))
    (should-error
     (devsy-backend-run-sync 'devsy '("5") nil 0.2)
     :type 'user-error)
    (should (< (- (float-time) start) 2.0))))

(ert-deftest devsy-test-copy-workspace-keeps-source-intact ()
  "Verify workspace copy supports same/cross-provider clone without stopping/deleting source."
  (let ((cmds '()))
    (cl-letf (((symbol-function 'devsy-backend-run-sync)
               (lambda (backend args &optional _allow _timeout)
                 (push (cons backend args) cmds)
                 "{\"id\":\"snap-copy-1\"}")))
      (let* ((ws (make-devsy-workspace :id "api-server"
                                       :backend 'devsy
                                       :provider "ssh-prod-a"
                                       :source "https://github.com/hwiorn/api"))
             (res (devsy-backend-copy-workspace ws "api-server-copy"
                                                :strategy 'snapshot
                                                :cleanup-snapshot t)))
        (should (equal (plist-get res :target-id) "api-server-copy"))
        (should (eq (plist-get res :strategy) 'snapshot))
        (let ((ordered (nreverse cmds)))
          ;; Restores to same provider with new workspace-id
          (should (cl-some (lambda (c) (and (member "restore" (cdr c))
                                            (member "ssh-prod-a" (cdr c))
                                            (member "api-server-copy" (cdr c))))
                           ordered))
          ;; Cleans up temp snapshot, NEVER stops or deletes source workspace
          (should (cl-some (lambda (c) (and (member "snapshot" (cdr c))
                                            (member "snap-copy-1" (cdr c))))
                           ordered))
          (should-not (cl-some (lambda (c) (member "stop" (cdr c))) ordered))
          (should-not (cl-some (lambda (c) (and (member "workspace" (cdr c))
                                                (member "delete" (cdr c))))
                               ordered)))))))

(ert-deftest devsy-test-git-sync-aborts-on-uncommitted-changes ()
  "Verify `git-sync' aborts with warning when uncommitted changes exist."
  (let ((push-called nil))
    (cl-letf (((symbol-function 'devsy-backend-run-sync)
               (lambda (_backend args &optional _allow _timeout)
                 (when (cl-some (lambda (a) (string-match-p "git push" a)) args)
                   (setq push-called t))
                 (if (cl-some (lambda (a) (string-match-p "git status" a)) args)
                     " M src/main.go\n?? notes.txt\n"
                   ""))))
      (let ((ws (make-devsy-workspace :id "api-server"
                                      :backend 'devsy
                                      :provider "ssh-prod-a"
                                      :source "https://github.com/hwiorn/api"
                                      :folder "/workspaces/api")))
        (should-error
         (devsy-backend-migrate-workspace ws "ssh-gpu-b" :strategy 'git-sync)
         :type 'user-error)
        (should-not push-called)))))

(ert-deftest devsy-test-git-sync-behind-upstream-abort-rebase-branch ()
  "Verify `git-sync' handles behind-upstream via abort, rebase, or temp branch."
  (let ((ws (make-devsy-workspace :id "api-server"
                                  :backend 'devsy
                                  :provider "ssh-prod-a"
                                  :source "https://github.com/hwiorn/api"
                                  :folder "/workspaces/api")))
    ;; 1. Default `abort' stops before push when behind > 0
    (let ((push-called nil))
      (cl-letf (((symbol-function 'devsy-backend-run-sync)
                 (lambda (_backend args &optional _allow _timeout)
                   (cond
                    ((cl-some (lambda (a) (string-match-p "git status" a)) args) "")
                    ((cl-some (lambda (a) (string-match-p "rev-list" a)) args) "2\t3\n")
                    ((cl-some (lambda (a) (string-match-p "git push" a)) args)
                     (setq push-called t) "")
                    (t "")))))
        (should-error
         (devsy-backend-migrate-workspace ws "ssh-gpu-b" :strategy 'git-sync :on-behind 'abort)
         :type 'user-error)
        (should-not push-called)))
    ;; 2. `rebase' runs git pull --rebase (with rebase --abort guard) before push
    (let ((cmds '()))
      (cl-letf (((symbol-function 'devsy-backend-run-sync)
                 (lambda (_backend args &optional _allow _timeout)
                   (push args cmds)
                   (cond
                    ((cl-some (lambda (a) (string-match-p "git status" a)) args) "")
                    ((cl-some (lambda (a) (string-match-p "rev-list" a)) args) "1\t2\n")
                    (t "")))))
        (devsy-backend-migrate-workspace ws "ssh-gpu-b"
                                         :strategy 'git-sync
                                         :source-action 'keep
                                         :on-behind 'rebase)
        (let ((ordered (nreverse cmds)))
          (should (cl-some (lambda (a) (cl-some (lambda (s) (string-match-p "git rebase --abort" s)) a))
                           ordered))
          (should (cl-some (lambda (a) (cl-some (lambda (s) (string-match-p "git push" s)) a))
                           ordered)))))
    ;; 3. `branch' pushes to a temporary migrate/ branch without touching origin/main
    (let ((cmds '()))
      (cl-letf (((symbol-function 'devsy-backend-run-sync)
                 (lambda (_backend args &optional _allow _timeout)
                   (push args cmds)
                   (cond
                    ((cl-some (lambda (a) (string-match-p "git status" a)) args) "")
                    ((cl-some (lambda (a) (string-match-p "rev-list" a)) args) "1\t4\n")
                    (t "")))))
        (let ((res (devsy-backend-migrate-workspace ws "ssh-gpu-b"
                                                    :strategy 'git-sync
                                                    :source-action 'keep
                                                    :on-behind 'branch)))
          (should (eq (plist-get res :strategy) 'git-sync-branch))
          (let ((ordered (nreverse cmds)))
            (should (cl-some (lambda (a) (cl-some (lambda (s) (string-match-p "refs/heads/migrate/api-server-" s)) a))
                             ordered))
            (should (cl-some (lambda (a) (cl-some (lambda (s) (string-match-p "git checkout -B" s)) a))
                             ordered))))))))

(ert-deftest devsy-test-sync-output-has-no-sentinel-noise ()
  "Verify `devsy-backend-run-sync' returns clean stdout without sentinel text."
  (let* ((devsy-executable "sh")
         (out (devsy-backend-run-sync 'devsy '("-c" "printf '{\"ok\":true}'") nil 2.0)))
    (should (equal out "{\"ok\":true}"))
    (should (alist-get 'ok (devsy-backend--safe-json-parse out)))))

(ert-deftest devsy-test-auth-source-lookup-and-askpass-env ()
  "Verify `devsy-auth' looks up secrets via `auth-source' and sets `SSH_ASKPASS'."
  (cl-letf (((symbol-function 'auth-source-search)
             (lambda (&rest spec)
               (when (equal (plist-get spec :host) "ralab03")
                 (list (list :host "ralab03" :user "gglee"
                             :secret (lambda () "s3cr3t")))))))
    (should (equal (devsy-auth-lookup-password "ralab03.rapeech.intra" "gglee") "s3cr3t")))
  (let* ((devsy-auth-use-askpass t)
         (script (devsy-auth-ensure-askpass-script))
         (env (devsy-auth-process-environment '("PATH=/usr/bin"))))
    (should (cl-some (lambda (e) (string-prefix-p "SSH_ASKPASS=" e)) env))
    (should (member "SSH_ASKPASS_REQUIRE=force" env))
    (should (file-executable-p script))
    (should (zerop (call-process "sh" nil nil nil "-n" script)))))

(ert-deftest devsy-test-async-migrate-and-ui-refresh ()
  "Verify async migration pipeline and async dashboard refresh are non-blocking."
  (let ((callback-result nil))
    (cl-letf (((symbol-function 'pop-to-buffer) (lambda (&rest _) nil))
              ((symbol-function 'devsy-backend-run-async-chain)
               (lambda (_bk _steps _buf on-done)
                 (funcall on-done t "{\"id\":\"snap-async-1\"}"))))
      (let ((ws (make-devsy-workspace :id "api-server"
                                      :backend 'devsy
                                      :provider "ssh-ralab02"
                                      :source "https://github.com/hwiorn/api")))
        (devsy-backend-migrate-workspace-async
         ws "ssh-ralab03"
         :strategy 'snapshot
         :new-id "api-server-ralab03"
         :callback (lambda (ok res) (setq callback-result (cons ok res))))
        (should (eq (car callback-result) t))
        (should (equal (plist-get (cdr callback-result) :target-id) "api-server-ralab03"))
        (should (equal (plist-get (cdr callback-result) :snapshot-id) "snap-async-1"))))))

(ert-deftest devsy-test-multi-workspace-isolation-and-buffer-detection ()
  "Verify concurrent multi-workspace dashboards, TRAMP detection, and op lock."
  ;; TRAMP buffer workspace auto-detection
  (should (equal (devsy-tramp-buffer-workspace-id "/devsy:api-a:/workspaces/api") "api-a"))
  (should (equal (devsy-tramp-buffer-workspace-id "/devpod:legacy-b:/app") "legacy-b"))
  (should (equal (devsy-tramp-buffer-workspace-id "/rpc:api-a.devsy:/workspaces/api") "api-a"))
  (should (equal (devsy-tramp-buffer-workspace-id "/ssh:user@api-a.devsy:/workspaces/api") "api-a"))
  (should (null (devsy-tramp-buffer-workspace-id "/tmp/local-project")))
  ;; Separate session dashboard buffers keep buffer-local provider isolation
  (let ((b1 (devsy-ui--ensure-buffer "default" "ssh-ralab02"))
        (b2 (devsy-ui--ensure-buffer "default" "ssh-ralab03")))
    (unwind-protect
        (progn
          (should-not (eq b1 b2))
          (should (equal (buffer-local-value 'devsy-provider-name b1) "ssh-ralab02"))
          (should (equal (buffer-local-value 'devsy-provider-name b2) "ssh-ralab03")))
      (when (buffer-live-p b1) (kill-buffer b1))
      (when (buffer-live-p b2) (kill-buffer b2))))
  ;; Same-workspace exclusive lock blocks conflict while different workspaces run freely
  (unwind-protect
      (progn
        (devsy-backend--acquire-op "ws-a" "migrate->b")
        (should-error (devsy-backend--acquire-op "ws-a" "delete") :type 'user-error)
        (should (devsy-backend--acquire-op "ws-b" "migrate->c")))
    (devsy-backend--release-op "ws-a")
    (devsy-backend--release-op "ws-b")))

(provide 'devsy-test)
;;; devsy-test.el ends here
