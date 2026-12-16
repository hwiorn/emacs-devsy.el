;;; devsy-ui.el --- Dashboard UI and Transient menus for emacs-devsy.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, processes, containers

;;; Commentary:
;; Pure built-in Emacs UI (`tabulated-list-mode' + `transient') for managing
;; devsy and devpod workspaces, providers, contexts, and snapshots without
;; needing the external GUI application.
;;
;; Features:
;; - Pinned top header-line with active view tabs, backend/context/provider
;;   status, and a live command bar that auto-hides while Transient is open.
;; - Multi-view dashboard: Workspaces, Providers, Contexts, Snapshots.
;; - Dired-style multi-marking (`m', `d', `u', `U', `K', `x') for bulk ops.
;; - Transient menus for workspace creation, A->B migration, and cleanup.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'devsy-backend)
(require 'devsy-tramp)
(require 'devsy-devcontainer)

;;;; Customization & Faces

(defcustom devsy-show-command-bar t
  "Non-nil means show a compact command bar in the `*devsy*' header-line.
Automatically hidden while a Transient menu is open."
  :type 'boolean
  :group 'devsy)

(defcustom devsy-custom-actions nil
  "Alist of user-defined custom actions `(LABEL . ARGS-OR-FN)'.
Each entry maps a label string to either a list of CLI argument strings
(with `%w' replaced by the workspace ID at point) or a function called
with the current workspace struct."
  :type '(alist :key-type string
                :value-type (choice (repeat string) function))
  :group 'devsy)

(defface devsy-status-running
  '((t :inherit success :weight bold))
  "Face for running workspaces."
  :group 'devsy)

(defface devsy-status-starting
  '((t :inherit warning :weight bold))
  "Face for starting or transitional workspaces."
  :group 'devsy)

(defface devsy-status-stopped
  '((t :inherit shadow))
  "Face for stopped workspaces."
  :group 'devsy)

(defface devsy-status-error
  '((t :inherit error :weight bold))
  "Face for errored workspaces."
  :group 'devsy)

(defface devsy-active-tab
  '((t :inherit mode-line-emphasis :weight bold))
  "Face for the active tab in the dashboard header-line."
  :group 'devsy)

(defface devsy-command-bar-key
  '((t :inherit help-key-binding :weight bold))
  "Face for keybinding hints in the top command bar."
  :group 'devsy)

(defface devsy-mark-flag
  '((t :inherit error :weight bold))
  "Face for delete-flagged (`D') rows."
  :group 'devsy)

(defface devsy-mark-select
  '((t :inherit warning :weight bold))
  "Face for marked (`*') rows."
  :group 'devsy)

;;;; Buffer-Local State

(defconst devsy-ui-buffer-name "*devsy*"
  "Name of the main devsy dashboard buffer.")

(defvar-local devsy-ui--view 'workspaces
  "Current dashboard view: `workspaces', `providers', `contexts', or `snapshots'.")

(defvar-local devsy-ui--marks nil
  "Alist mapping row ID string to mark character (`?*' or `?D').")

(defvar-local devsy-ui--items nil
  "Cached list of structs currently displayed in the dashboard.")

(defvar-local devsy-ui--active-provider-cache nil
  "Cached active provider name for header-line display.")

(defvar-local devsy-ui--active-context-cache nil
  "Cached active context name for header-line display.")

(defvar-local devsy-ui--refreshing-p nil
  "Non-nil while an asynchronous dashboard refresh is in progress.")

(defvar-local devsy-ui--refresh-gen 0
  "Monotonic counter used to discard stale async refresh responses.")

(defvar devsy-ui--transient-open-p nil
  "Non-nil while a `devsy' Transient popup is currently active.")

;;;; Transient Command-Bar Auto-Hide Hooks

(defun devsy-ui--sync-all-header-lines ()
  "Refresh header-line in all live `devsy-mode' buffers."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'devsy-mode)
          (devsy-ui--update-header-line))))))

(defun devsy-ui--on-transient-setup ()
  "Hide the top command bar while a Transient menu is displayed."
  (setq devsy-ui--transient-open-p t)
  (devsy-ui--sync-all-header-lines))

(defun devsy-ui--on-transient-exit ()
  "Restore the top command bar after a Transient menu exits."
  (setq devsy-ui--transient-open-p nil)
  (devsy-ui--sync-all-header-lines))

(add-hook 'transient-setup-buffer-hook #'devsy-ui--on-transient-setup)
(add-hook 'transient-exit-hook #'devsy-ui--on-transient-exit)

;;;; Formatting Helpers

(defun devsy-ui--format-status (status)
  "Format workspace STATUS with indicator dot and face."
  (let ((down (downcase (or status "unknown"))))
    (cond
     ((string-match-p "run\\|ready\\|active" down)
      (propertize (format "● %s" status) 'face 'devsy-status-running))
     ((string-match-p "start\\|build\\|pend\\|creat" down)
      (propertize (format "◐ %s" status) 'face 'devsy-status-starting))
     ((string-match-p "err\\|fail" down)
      (propertize (format "✕ %s" status) 'face 'devsy-status-error))
     (t
      (propertize (format "○ %s" (or status "Stopped")) 'face 'devsy-status-stopped)))))

(defun devsy-ui--format-mark (id)
  "Return propertized mark string for row ID."
  (pcase (alist-get id devsy-ui--marks nil nil #'string=)
    (?D (propertize "D" 'face 'devsy-mark-flag))
    (?* (propertize "*" 'face 'devsy-mark-select))
    (_ " ")))

(defun devsy-ui--short-source (source)
  "Shorten SOURCE URL or path for compact table display."
  (let ((s (or source "")))
    (replace-regexp-in-string
     "\\`https?://" ""
     (replace-regexp-in-string (concat "\\`" (regexp-quote (expand-file-name "~"))) "~" s))))

(defun devsy-ui--short-time (ts)
  "Format ISO timestamp TS into compact display string."
  (if (and (stringp ts) (>= (length ts) 10))
      (substring ts 0 10)
    (or ts "-")))

(defun devsy-ui--command-bar-string ()
  "Build compact view-aware command bar string for the top header-line."
  (let ((hints
         (pcase devsy-ui--view
           ('workspaces
            '(("?" . "Menu") ("RET" . "Open") ("+" . "Up") ("s" . "Stop")
              ("M" . "Migrate") ("K" . "Cleanup") ("m/d/x" . "Mark/Exec") ("g" . "Refresh")))
           ('providers
            '(("?" . "Menu") ("RET" . "Use") ("a" . "Add") ("d" . "Delete") ("g" . "Refresh")))
           ('contexts
            '(("?" . "Menu") ("RET" . "Use") ("c" . "Create") ("d" . "Delete") ("g" . "Refresh")))
           ('snapshots
            '(("?" . "Menu") ("c" . "Create") ("R" . "Restore->Prov") ("d" . "Delete") ("g" . "Refresh"))))))
    (mapconcat
     (lambda (pair)
       (concat (propertize (car pair) 'face 'devsy-command-bar-key)
               ":" (cdr pair)))
     hints "  ")))

(defun devsy-ui--tab-label (key view title)
  "Format a header-line tab label with KEY, VIEW symbol, and TITLE."
  (let ((text (format "%s:%s" key title)))
    (if (eq devsy-ui--view view)
        (propertize (format "[%s]" text) 'face 'devsy-active-tab)
      (propertize text 'face 'shadow))))

(defun devsy-ui--update-header-line ()
  "Update `header-line-format' with tabs, context status, and optional command bar."
  (let* ((bk (devsy-backend-active))
         (ctx (or devsy-context-name devsy-ui--active-context-cache "default"))
         (prov (or devsy-provider-name devsy-ui--active-provider-cache "default"))
         (eff (devsy-tramp-effective-transport))
         (tramp-label (if (eq devsy-tramp-transport 'auto)
                          (format "auto(%s)" eff)
                        (symbol-name devsy-tramp-transport)))
         (tabs (mapconcat #'identity
                          (list (devsy-ui--tab-label "1" 'workspaces "Workspaces")
                                (devsy-ui--tab-label "2" 'providers "Providers")
                                (devsy-ui--tab-label "3" 'contexts "Contexts")
                                (devsy-ui--tab-label "4" 'snapshots "Snapshots"))
                          " "))
         (status (format "%s  ctx:%s  prov:%s  tramp:%s%s"
                         bk ctx prov tramp-label
                         (if devsy-ui--refreshing-p "  [refreshing...]" "")))
         (show-bar (and devsy-show-command-bar (not devsy-ui--transient-open-p))))
    (setq header-line-format
          (if show-bar
              (format " %s  |  %s  |  %s"
                      tabs status (devsy-ui--command-bar-string))
            (format " %s  |  %s" tabs status)))
    (force-mode-line-update)))

;;;; Table Rendering & Views

(defun devsy-ui--columns-for-view (view)
  "Return `tabulated-list-format' vector for VIEW."
  (pcase view
    ('workspaces
     [("M" 2 nil)
      ("Name" 18 t)
      ("Status" 12 t)
      ("Provider" 14 t)
      ("Source" 28 t)
      ("Path" 20 t)
      ("Updated" 11 t)])
    ('providers
     [("M" 2 nil)
      ("Name" 20 t)
      ("Default" 10 t)
      ("Source" 34 t)
      ("State" 14 t)])
    ('contexts
     [("M" 2 nil)
      ("Name" 24 t)
      ("Default" 10 t)])
    ('snapshots
     [("M" 2 nil)
      ("ID" 20 t)
      ("Workspace" 18 t)
      ("Provider" 14 t)
      ("Created" 12 t)
      ("Message" 24 t)])))

(defun devsy-ui--entries-for-view (view)
  "Fetch backend items and build `tabulated-list-entries' for VIEW."
  (let ((bk (devsy-backend-active)))
    (pcase view
      ('workspaces
       (let ((items (devsy-backend-list-workspaces bk)))
         (setq devsy-ui--items items)
         (mapcar
          (lambda (ws)
            (let ((id (devsy-workspace-id ws)))
              (list id
                    (vector (devsy-ui--format-mark id)
                            id
                            (devsy-ui--format-status (devsy-workspace-status ws))
                            (or (devsy-workspace-provider ws) "")
                            (devsy-ui--short-source (devsy-workspace-source ws))
                            (or (devsy-workspace-folder ws) "")
                            (devsy-ui--short-time (devsy-workspace-last-used ws))))))
          items)))
      ('providers
       (let ((items (devsy-backend-list-providers bk)))
         (setq devsy-ui--items items)
         (mapcar
          (lambda (prov)
            (let ((name (devsy-provider-name prov)))
              (list name
                    (vector (devsy-ui--format-mark name)
                            name
                            (if (devsy-provider-default-p prov)
                                (propertize "★ Active" 'face 'devsy-status-running)
                              "")
                            (devsy-ui--short-source (devsy-provider-source prov))
                            (if (devsy-provider-initialized prov) "Initialized" "Configured")))))
          items)))
      ('contexts
       (let ((items (devsy-backend-list-contexts bk)))
         (setq devsy-ui--items items)
         (mapcar
          (lambda (ctx)
            (let ((name (devsy-context-name ctx)))
              (list name
                    (vector (devsy-ui--format-mark name)
                            name
                            (if (devsy-context-default-p ctx)
                                (propertize "★ Active" 'face 'devsy-status-running)
                              "")))))
          items)))
      ('snapshots
       (if (not (devsy-backend-supports-p bk 'snapshot))
           (progn
             (setq devsy-ui--items nil)
             (message "Snapshots are only supported on the `devsy' backend (active: %s)" bk)
             nil)
         (let ((items (devsy-backend-list-snapshots bk)))
           (setq devsy-ui--items items)
           (mapcar
            (lambda (snap)
              (let ((id (devsy-snapshot-id snap)))
                (list id
                      (vector (devsy-ui--format-mark id)
                              id
                              (or (devsy-snapshot-workspace-id snap) "")
                              (or (devsy-snapshot-provider snap) "")
                              (devsy-ui--short-time (devsy-snapshot-created-at snap))
                              (or (devsy-snapshot-message snap) "")))))
            items)))))))

(defun devsy-ui--refresh-header-metadata ()
  "Refresh cached active provider and context names."
  (let* ((bk (devsy-backend-active))
         (provs (devsy-backend-list-providers bk))
         (ctxs (devsy-backend-list-contexts bk))
         (def-prov (cl-find-if #'devsy-provider-default-p provs))
         (def-ctx (cl-find-if #'devsy-context-default-p ctxs)))
    (setq devsy-ui--active-provider-cache (and def-prov (devsy-provider-name def-prov)))
    (setq devsy-ui--active-context-cache (and def-ctx (devsy-context-name def-ctx)))))

(defun devsy-ui--format-rows-for-view (view items)
  "Convert struct ITEMS into `tabulated-list-entries' for VIEW."
  (pcase view
    ('workspaces
     (mapcar
      (lambda (ws)
        (let ((id (devsy-workspace-id ws)))
          (list id
                (vector (devsy-ui--format-mark id)
                        id
                        (devsy-ui--format-status (devsy-workspace-status ws))
                        (or (devsy-workspace-provider ws) "")
                        (devsy-ui--short-source (devsy-workspace-source ws))
                        (or (devsy-workspace-folder ws) "")
                        (devsy-ui--short-time (devsy-workspace-last-used ws))))))
      items))
    ('providers
     (mapcar
      (lambda (prov)
        (let ((name (devsy-provider-name prov)))
          (list name
                (vector (devsy-ui--format-mark name)
                        name
                        (if (devsy-provider-default-p prov)
                            (propertize "★ Active" 'face 'devsy-status-running)
                          "")
                        (devsy-ui--short-source (devsy-provider-source prov))
                        (if (devsy-provider-initialized prov) "Initialized" "Configured")))))
      items))
    ('contexts
     (mapcar
      (lambda (ctx)
        (let ((name (devsy-context-name ctx)))
          (list name
                (vector (devsy-ui--format-mark name)
                        name
                        (if (devsy-context-default-p ctx)
                            (propertize "★ Active" 'face 'devsy-status-running)
                          "")))))
      items))
    ('snapshots
     (mapcar
      (lambda (snap)
        (let ((id (devsy-snapshot-id snap)))
          (list id
                (vector (devsy-ui--format-mark id)
                        id
                        (or (devsy-snapshot-workspace-id snap) "")
                        (or (devsy-snapshot-provider snap) "")
                        (devsy-ui--short-time (devsy-snapshot-created-at snap))
                        (or (devsy-snapshot-message snap) "")))))
      items))))

(defun devsy-ui-refresh-async ()
  "Refresh the current `*devsy*' dashboard view asynchronously without freezing."
  (interactive)
  (let* ((buf (current-buffer))
         (bk (devsy-backend-active))
         (view devsy-ui--view)
         (gen (cl-incf devsy-ui--refresh-gen)))
    (setq devsy-ui--refreshing-p t)
    (setq tabulated-list-format (devsy-ui--columns-for-view view))
    (tabulated-list-init-header)
    (devsy-ui--update-header-line)
    ;; Refresh provider/context header badges asynchronously
    (when (devsy-backend-available-p bk)
      (devsy-backend-run-async-capture
       bk (devsy-backend-build-args bk 'provider-list)
       (lambda (code stdout _stderr)
         (when (and (zerop code) (buffer-live-p buf))
           (let* ((provs (devsy-backend-parse-providers bk stdout))
                  (def-p (cl-find-if #'devsy-provider-default-p provs)))
             (with-current-buffer buf
               (when (= devsy-ui--refresh-gen gen)
                 (setq devsy-ui--active-provider-cache
                       (and def-p (devsy-provider-name def-p)))
                 (devsy-ui--update-header-line)))))))
      (devsy-backend-run-async-capture
       bk (devsy-backend-build-args bk 'context-list)
       (lambda (code stdout _stderr)
         (when (and (zerop code) (buffer-live-p buf))
           (let* ((ctxs (devsy-backend-parse-contexts bk stdout))
                  (def-c (cl-find-if #'devsy-context-default-p ctxs)))
             (with-current-buffer buf
               (when (= devsy-ui--refresh-gen gen)
                 (setq devsy-ui--active-context-cache
                       (and def-c (devsy-context-name def-c)))
                 (devsy-ui--update-header-line))))))))
    ;; Fetch active view rows asynchronously
    (let ((op (pcase view
                ('workspaces 'workspace-list)
                ('providers 'provider-list)
                ('contexts 'context-list)
                ('snapshots 'snapshot-list))))
      (cond
       ((not (devsy-backend-available-p bk))
        (setq devsy-ui--refreshing-p nil
              devsy-ui--items nil
              tabulated-list-entries nil)
        (tabulated-list-print t)
        (devsy-ui--update-header-line))
       ((and (eq view 'snapshots) (not (devsy-backend-supports-p bk 'snapshot)))
        (setq devsy-ui--refreshing-p nil
              devsy-ui--items nil
              tabulated-list-entries nil)
        (tabulated-list-print t)
        (devsy-ui--update-header-line)
        (message "Snapshots are only supported on the `devsy' backend"))
       (t
        (devsy-backend-run-async-capture
         bk (devsy-backend-build-args bk op)
         (lambda (code stdout _stderr)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (when (and (= devsy-ui--refresh-gen gen) (eq devsy-ui--view view))
                 (let ((items (when (zerop code)
                                (pcase view
                                  ('workspaces
                                   (let ((ws (devsy-backend-parse-workspaces bk stdout)))
                                     (puthash (devsy-backend--cache-key bk)
                                              (cons (float-time) ws)
                                              devsy-backend--workspace-cache)
                                     ws))
                                  ('providers (devsy-backend-parse-providers bk stdout))
                                  ('contexts (devsy-backend-parse-contexts bk stdout))
                                  ('snapshots (devsy-backend-parse-snapshots bk stdout))))))
                   (setq devsy-ui--refreshing-p nil
                         devsy-ui--items items
                         tabulated-list-entries (devsy-ui--format-rows-for-view view items))
                   (tabulated-list-print t)
                   (devsy-ui--update-header-line))))))))))))

(defun devsy-ui-refresh ()
  "Refresh the current `*devsy*' dashboard view synchronously."
  (interactive)
  (devsy-backend-clear-cache)
  (devsy-ui--refresh-header-metadata)
  (setq devsy-ui--refreshing-p nil)
  (setq tabulated-list-format (devsy-ui--columns-for-view devsy-ui--view))
  (setq tabulated-list-entries (devsy-ui--entries-for-view devsy-ui--view))
  (tabulated-list-init-header)
  (tabulated-list-print t)
  (devsy-ui--update-header-line))

(defun devsy-ui-switch-view (view)
  "Switch the `*devsy*' dashboard to VIEW asynchronously."
  (setq devsy-ui--view view)
  (setq devsy-ui--marks nil)
  (if noninteractive
      (devsy-ui-refresh)
    (devsy-ui-refresh-async)))

(defun devsy-ui-view-workspaces ()
  "Switch dashboard to the Workspaces view."
  (interactive)
  (devsy-ui-switch-view 'workspaces))

(defun devsy-ui-view-providers ()
  "Switch dashboard to the Providers view."
  (interactive)
  (devsy-ui-switch-view 'providers))

(defun devsy-ui-view-contexts ()
  "Switch dashboard to the Contexts view."
  (interactive)
  (devsy-ui-switch-view 'contexts))

(defun devsy-ui-view-snapshots ()
  "Switch dashboard to the Snapshots view."
  (interactive)
  (devsy-ui-switch-view 'snapshots))

(defun devsy-ui-next-view ()
  "Cycle to the next dashboard view."
  (interactive)
  (let* ((order '(workspaces providers contexts snapshots))
         (pos (or (cl-position devsy-ui--view order) 0))
         (next (nth (mod (1+ pos) (length order)) order)))
    (devsy-ui-switch-view next)))

;;;; Row Lookup & Dired-Style Marking

(defun devsy-ui--current-item ()
  "Return the struct for the row at point, or nil."
  (let ((id (tabulated-list-get-id)))
    (when id
      (pcase devsy-ui--view
        ('workspaces (cl-find id devsy-ui--items :key #'devsy-workspace-id :test #'string=))
        ('providers (cl-find id devsy-ui--items :key #'devsy-provider-name :test #'string=))
        ('contexts (cl-find id devsy-ui--items :key #'devsy-context-name :test #'string=))
        ('snapshots (cl-find id devsy-ui--items :key #'devsy-snapshot-id :test #'string=))))))

(defun devsy-ui--set-mark (id char)
  "Set mark CHAR (`?*', `?D', or nil) on row ID."
  (if char
      (setf (alist-get id devsy-ui--marks nil nil #'string=) char)
    (setq devsy-ui--marks (assoc-delete-all id devsy-ui--marks #'string=))))

(defun devsy-ui--flagged-ids (char)
  "Return list of row IDs currently marked with CHAR."
  (let (res)
    (dolist (pair devsy-ui--marks)
      (when (eq (cdr pair) char)
        (push (car pair) res)))
    (nreverse res)))

(defun devsy-ui--redraw-marks ()
  "Update table rows to reflect current `devsy-ui--marks' without re-querying CLI."
  (let ((line (line-number-at-pos)))
    (dolist (entry tabulated-list-entries)
      (aset (cadr entry) 0 (devsy-ui--format-mark (car entry))))
    (tabulated-list-print t)
    (goto-char (point-min))
    (forward-line (max 0 (1- line)))))

(defun devsy-ui-mark ()
  "Mark the current row with `*' and move to the next line."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devsy-ui--set-mark id ?*)
    (devsy-ui--redraw-marks)
    (forward-line 1)))

(defun devsy-ui-flag-delete ()
  "Flag the current row with `D' for deletion and move to the next line."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devsy-ui--set-mark id ?D)
    (devsy-ui--redraw-marks)
    (forward-line 1)))

(defun devsy-ui-unmark ()
  "Remove any mark on the current row and move to the next line."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devsy-ui--set-mark id nil)
    (devsy-ui--redraw-marks)
    (forward-line 1)))

(defun devsy-ui-unmark-all ()
  "Clear all marks and delete flags in the current dashboard."
  (interactive)
  (setq devsy-ui--marks nil)
  (devsy-ui--redraw-marks))

(defun devsy-ui-flag-stopped-workspaces ()
  "Flag all stopped workspaces with `D' for bulk cleanup."
  (interactive)
  (unless (eq devsy-ui--view 'workspaces)
    (devsy-ui-switch-view 'workspaces))
  (let ((count 0))
    (dolist (ws devsy-ui--items)
      (when (string-match-p "stop\\|exited\\|inactive"
                            (downcase (or (devsy-workspace-status ws) "")))
        (devsy-ui--set-mark (devsy-workspace-id ws) ?D)
        (cl-incf count)))
    (devsy-ui--redraw-marks)
    (message "Flagged %d stopped workspace(s) for deletion (press `x' to execute)" count)))

(defun devsy-ui-execute-marked (&optional force remove-volumes)
  "Execute flagged deletions (`D') and marked stops (`*') asynchronously.
Optional FORCE and REMOVE-VOLUMES pass `--force' and `--remove-volumes'."
  (interactive)
  (let ((bk (devsy-backend-active))
        (to-delete (devsy-ui--flagged-ids ?D))
        (to-stop (devsy-ui--flagged-ids ?*))
        (steps nil))
    (when (and (null to-delete) (null to-stop))
      (user-error "No marked or flagged items"))
    (when (and to-delete
               (yes-or-no-p (format "Delete %d %s (%s)? "
                                    (length to-delete) devsy-ui--view
                                    (string-join to-delete ", "))))
      (dolist (id to-delete)
        (push (list :label (format "delete %s" id)
                    :args (pcase devsy-ui--view
                            ('workspaces
                             (devsy-backend-build-args
                              bk 'workspace-delete id
                              (list :force force :remove-volumes remove-volumes)))
                            ('providers (devsy-backend-build-args bk 'provider-delete id))
                            ('contexts (devsy-backend-build-args bk 'context-delete id))
                            ('snapshots (devsy-backend-build-args bk 'snapshot-delete id)))
                    :allow-fail t)
              steps)
        (devsy-ui--set-mark id nil)))
    (when (and to-stop (eq devsy-ui--view 'workspaces)
               (yes-or-no-p (format "Stop %d workspace(s) (%s)? "
                                    (length to-stop) (string-join to-stop ", "))))
      (dolist (id to-stop)
        (push (list :label (format "stop %s" id)
                    :args (devsy-backend-build-args bk 'workspace-stop id)
                    :allow-fail t)
              steps)
        (devsy-ui--set-mark id nil)))
    (when steps
      (let ((dash (current-buffer)))
        (devsy-ui--redraw-marks)
        (message "Running %d bulk action(s) in background..." (length steps))
        (devsy-backend-run-async-chain
         bk (nreverse steps) "*devsy-bulk*"
         (lambda (_ok _out)
           (when (buffer-live-p dash)
             (with-current-buffer dash
               (if noninteractive (devsy-ui-refresh) (devsy-ui-refresh-async))))
           (message "Finished bulk action(s)")))))))

;;;; Primary Row Actions

(defun devsy-ui--require-workspace ()
  "Return the workspace struct at point, or signal `user-error'."
  (unless (eq devsy-ui--view 'workspaces)
    (user-error "Switch to the Workspaces view (`1') first"))
  (or (devsy-ui--current-item)
      (user-error "No workspace at point")))

(defun devsy-ui-act-primary ()
  "Perform the primary action (`RET') for the item at point."
  (interactive)
  (let ((item (devsy-ui--current-item)))
    (unless item
      (user-error "No item at point"))
    (pcase devsy-ui--view
      ('workspaces (devsy-tramp-open-dired item))
      ('providers
       (devsy-backend-use-provider (devsy-provider-name item))
       (devsy-ui-refresh))
      ('contexts
       (devsy-backend-use-context (devsy-context-name item))
       (devsy-ui-refresh))
      ('snapshots (devsy-ui-restore-snapshot-at-point)))))

(defun devsy-ui-open-rpc ()
  "Open workspace at point via `tramp-rpc' (`/rpc:<ws>.<domain>:')."
  (interactive)
  (devsy-tramp-open-dired (devsy-ui--require-workspace) 'rpc))

(defun devsy-ui-open-ssh ()
  "Open workspace at point via OpenSSH (`/ssh:<ws>.<domain>:')."
  (interactive)
  (devsy-tramp-open-dired (devsy-ui--require-workspace) 'ssh))

(defun devsy-ui-open-method ()
  "Open workspace at point via custom TRAMP method (`/devsy:' or `/devpod:')."
  (interactive)
  (devsy-tramp-open-dired (devsy-ui--require-workspace) 'method))

(defun devsy-ui-open-project ()
  "Open workspace at point with `project-find-file' over TRAMP."
  (interactive)
  (devsy-tramp-open-project (devsy-ui--require-workspace)))

(defun devsy-ui-open-shell ()
  "Open an interactive shell inside workspace at point."
  (interactive)
  (devsy-tramp-shell (devsy-ui--require-workspace)))

(defun devsy-ui-copy-tramp-path ()
  "Copy TRAMP path for workspace at point."
  (interactive)
  (devsy-tramp-copy-path (devsy-ui--require-workspace)))

(defun devsy-ui-stop-at-point ()
  "Stop the workspace at point in its own dedicated output buffer."
  (interactive)
  (let* ((ws (devsy-ui--require-workspace))
         (id (devsy-workspace-id ws))
         (dash (current-buffer)))
    (devsy-backend-run-async
     (devsy-workspace-backend ws)
     (devsy-backend-build-args (devsy-workspace-backend ws) 'workspace-stop id)
     (format "*devsy:stop:%s*" id)
     (lambda (_code _buf)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devsy-ui-refresh) (devsy-ui-refresh-async))))))
    (message "Stopping workspace `%s'..." id)))

(defun devsy-ui-start-at-point (&optional recreate)
  "Start or resume the workspace at point.
With prefix arg RECREATE, pass `--recreate' to rebuild the container."
  (interactive "P")
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (id (devsy-workspace-id ws))
         (dash (current-buffer))
         (out-buf (format "*devsy:%s:%s*" (if recreate "rebuild" "up") id)))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'workspace-up id
                                  (list :ide "none" :recreate (and recreate t)))
     out-buf
     (lambda (_code _buf)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devsy-ui-refresh) (devsy-ui-refresh-async))))))
    (pop-to-buffer out-buf)
    (message "%s workspace `%s'..." (if recreate "Rebuilding" "Starting") id)))

(defun devsy-ui-rebuild-at-point ()
  "Rebuild workspace at point (`--recreate') or restore snapshot."
  (interactive)
  (if (eq devsy-ui--view 'snapshots)
      (devsy-ui-restore-snapshot-at-point)
    (devsy-ui-start-at-point t)))

(defun devsy-ui-rename-at-point (new-name)
  "Rename the workspace at point to NEW-NAME (`devsy' backend)."
  (interactive
   (let ((ws (devsy-ui--require-workspace)))
     (list (read-string (format "Rename workspace `%s' to: " (devsy-workspace-id ws))))))
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws)))
    (unless (eq bk 'devsy)
      (user-error "Workspace rename requires the `devsy' backend"))
    (devsy-backend-run-sync bk (devsy-backend-build-args bk 'workspace-rename (devsy-workspace-id ws) new-name))
    (devsy-backend-clear-cache)
    (devsy-ui-refresh)
    (message "Renamed `%s' -> `%s'" (devsy-workspace-id ws) new-name)))

(defun devsy-ui-forward-port-at-point (spec)
  "Forward port SPEC (e.g. `8080:8080') for the workspace at point."
  (interactive "sPort forward spec (local:remote, e.g. 8080:8080): ")
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (buf-name (format "*devsy-port:%s:%s*" (devsy-workspace-id ws) spec)))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'workspace-forward-port (devsy-workspace-id ws) spec)
     buf-name)
    (message "Forwarding %s for `%s' (see %s)" spec (devsy-workspace-id ws) buf-name)))

(defun devsy-ui-set-option (key value)
  "Set provider or context option KEY=VALUE on the item at point."
  (interactive "sOption key (e.g. HOST, DOCKER_PATH): \nsOption value: ")
  (let ((bk (devsy-backend-active))
        (id (tabulated-list-get-id)))
    (unless id (user-error "No item at point"))
    (pcase devsy-ui--view
      ('providers
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'provider-set-option id key value))
       (message "Set provider `%s' option %s=%s" id key value))
      ('contexts
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'context-set-option id key value))
       (message "Set context `%s' option %s=%s" id key value))
      (_ (user-error "Switch to Providers (`2') or Contexts (`3') view to set options")))
    (devsy-ui-refresh)))

(defun devsy-ui-run-custom-command ()
  "Run a custom `devsy-custom-actions' entry or arbitrary backend CLI args."
  (interactive)
  (let* ((bk (devsy-backend-active))
         (ws (and (eq devsy-ui--view 'workspaces) (devsy-ui--current-item)))
         (labels (mapcar #'car devsy-custom-actions))
         (choice (if labels
                     (completing-read "Custom action (or type raw CLI args): " labels nil nil)
                   (read-string (format "%s args: " bk))))
         (entry (assoc choice devsy-custom-actions)))
    (cond
     ((and entry (functionp (cdr entry)))
      (funcall (cdr entry) ws))
     ((and entry (listp (cdr entry)))
      (let ((args (mapcar (lambda (a)
                            (if (and ws (string= a "%w"))
                                (devsy-workspace-id ws)
                              a))
                          (cdr entry))))
        (devsy-backend-run-async bk args "*devsy-custom*")
        (pop-to-buffer "*devsy-custom*")))
     (t
      (let ((args (split-string-and-unquote choice)))
        (devsy-backend-run-async bk args "*devsy-custom*")
        (pop-to-buffer "*devsy-custom*"))))))

(defun devsy-ui-logs-at-point ()
  "Display logs for the workspace at point."
  (interactive)
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (buf-name (format "*devsy-logs:%s*" (devsy-workspace-id ws))))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'workspace-logs (devsy-workspace-id ws) '(:follow t))
     buf-name)
    (pop-to-buffer buf-name)))

(defun devsy-ui-describe-at-point ()
  "Inspect JSON metadata for the item at point across all views."
  (interactive)
  (let* ((bk (devsy-backend-active))
         (id (tabulated-list-get-id))
         (out (pcase devsy-ui--view
                ('workspaces
                 (let ((ws (devsy-ui--require-workspace)))
                   (devsy-backend-run-sync
                    (devsy-workspace-backend ws)
                    (devsy-backend-build-args (devsy-workspace-backend ws) 'workspace-describe (devsy-workspace-id ws)))))
                ('providers
                 (unless id (user-error "No provider at point"))
                 (devsy-backend-run-sync bk (devsy-backend-build-args bk 'provider-get id)))
                ('contexts
                 (unless id (user-error "No context at point"))
                 (devsy-backend-run-sync bk (devsy-backend-build-args bk 'context-get id)))
                ('snapshots
                 (let ((item (devsy-ui--current-item)))
                   (unless item (user-error "No snapshot at point"))
                   (json-encode (devsy-snapshot-raw item))))))
         (buf (get-buffer-create (format "*devsy-describe:%s*" (or id devsy-ui--view)))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (or out ""))
        (when (fboundp 'json-pretty-print-buffer)
          (ignore-errors (json-pretty-print-buffer)))
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buf)))

(defun devsy-ui-exec-at-point (command)
  "Execute shell COMMAND inside the workspace at point."
  (interactive "sCommand to run in workspace: ")
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (buf-name (format "*devsy-exec:%s*" (devsy-workspace-id ws))))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'workspace-exec (devsy-workspace-id ws) (list "sh" "-c" command))
     buf-name)
    (pop-to-buffer buf-name)))

(defun devsy-ui-create-snapshot-at-point (&optional msg)
  "Create a snapshot of the workspace at point with optional MSG."
  (interactive (list (read-string "Snapshot message (optional): ")))
  (let* ((ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws)))
    (unless (devsy-backend-supports-p bk 'snapshot)
      (user-error "Snapshots require the `devsy' backend"))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'snapshot-create (devsy-workspace-id ws) msg)
     "*devsy-output*"
     (lambda (code _buf)
       (if (zerop code)
           (message "Snapshot created for `%s'" (devsy-workspace-id ws))
         (message "Snapshot failed (exit %d); see *devsy-output*" code))))
    (message "Creating snapshot for `%s'..." (devsy-workspace-id ws))))

(defun devsy-ui-add-provider (source &optional name)
  "Add a provider from SOURCE with optional NAME."
  (interactive
   (list (read-string "Provider source (e.g. docker, ssh, kubernetes, or URL): ")
         (read-string "Provider alias name (optional): ")))
  (let ((bk (devsy-backend-active)))
    (devsy-backend-run-sync bk (devsy-backend-build-args bk 'provider-add source name))
    (devsy-backend-clear-cache)
    (when (derived-mode-p 'devsy-mode) (devsy-ui-refresh))
    (message "Added provider `%s'" (if (string-empty-p (or name "")) source name))))

(defun devsy-ui-create-item ()
  "Create a context or snapshot depending on the active dashboard view."
  (interactive)
  (pcase devsy-ui--view
    ('contexts
     (let* ((bk (devsy-backend-active))
            (name (read-string "New context name: ")))
       (when (string-empty-p name)
         (user-error "Context name cannot be empty"))
       (devsy-backend-run-sync bk (devsy-backend-build-args bk 'context-create name))
       (devsy-ui-refresh)
       (message "Created context `%s'" name)))
    ('snapshots (call-interactively #'devsy-ui-create-snapshot-at-point))
    ('providers (call-interactively #'devsy-ui-add-provider))
    (_ (call-interactively #'devsy-up-transient))))

(defun devsy-ui-restore-snapshot-at-point ()
  "Restore the snapshot at point onto a chosen target provider."
  (interactive)
  (let* ((snap (devsy-ui--current-item))
         (bk (devsy-backend-active))
         (providers (mapcar #'devsy-provider-name (devsy-backend-list-providers bk)))
         (target (completing-read "Target provider: " providers nil nil)))
    (unless (devsy-snapshot-p snap)
      (user-error "No snapshot at point"))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'snapshot-restore (devsy-snapshot-id snap) target)
     "*devsy-output*"
     (lambda (_code _buf)
       (when-let* ((buf (get-buffer devsy-ui-buffer-name)))
         (with-current-buffer buf (devsy-ui-refresh)))))
    (message "Restoring snapshot `%s' to provider `%s'..." (devsy-snapshot-id snap) target)))

;;;; Switching Settings (Provider, Context, Transport, Backend)

(defun devsy-ui-switch-provider ()
  "Interactively switch active provider."
  (interactive)
  (let* ((bk (devsy-backend-active))
         (provs (mapcar #'devsy-provider-name (devsy-backend-list-providers bk)))
         (choice (completing-read "Switch provider: " provs nil nil)))
    (when (and choice (not (string-empty-p choice)))
      (devsy-backend-use-provider choice bk)
      (when (derived-mode-p 'devsy-mode) (devsy-ui-refresh)))))

(defun devsy-ui-switch-context ()
  "Interactively switch active context."
  (interactive)
  (let* ((bk (devsy-backend-active))
         (ctxs (mapcar #'devsy-context-name (devsy-backend-list-contexts bk)))
         (choice (completing-read "Switch context: " ctxs nil nil)))
    (when (and choice (not (string-empty-p choice)))
      (devsy-backend-use-context choice bk)
      (when (derived-mode-p 'devsy-mode) (devsy-ui-refresh)))))

(defun devsy-ui-switch-transport ()
  "Interactively switch `devsy-tramp-transport'."
  (interactive)
  (let ((choice (intern (completing-read "TRAMP transport: "
                                         '("auto" "rpc" "ssh" "method")
                                         nil t))))
    (setq devsy-tramp-transport choice)
    (when (derived-mode-p 'devsy-mode) (devsy-ui--update-header-line))
    (message "TRAMP transport set to `%s' (effective: %s)"
             choice (devsy-tramp-effective-transport))))

(defun devsy-ui-switch-backend ()
  "Interactively switch `devsy-backend' (`auto', `devsy', `devpod')."
  (interactive)
  (let ((choice (intern (completing-read "Backend: " '("auto" "devsy" "devpod") nil t))))
    (setq devsy-backend choice)
    (devsy-backend-clear-cache)
    (when (derived-mode-p 'devsy-mode) (devsy-ui-refresh))
    (message "Active backend: %s" (devsy-backend-active))))

(defun devsy-ui-toggle-command-bar ()
  "Toggle visibility of the top command bar in `*devsy*'."
  (interactive)
  (setq devsy-show-command-bar (not devsy-show-command-bar))
  (devsy-ui--sync-all-header-lines))

;;;; Transient Menus

(defun devsy-ui--up-execute ()
  "Execute `workspace up' using active Transient arguments."
  (interactive)
  (let* ((args (transient-args 'devsy-up-transient))
         (source (read-string "Workspace source (git URL, local path, or image): "
                              default-directory))
         (prov (transient-arg-value "--provider=" args))
         (ide (or (transient-arg-value "--ide=" args) "none"))
         (opts (list :provider prov
                     :ide ide
                     :detach (member "--detach" args)
                     :recreate (member "--recreate" args)))
         (bk (devsy-backend-active)))
    (devsy-backend-run-async
     bk (devsy-backend-build-args bk 'workspace-up source opts)
     "*devsy-output*"
     (lambda (_code _buf)
       (when-let* ((buf (get-buffer devsy-ui-buffer-name)))
         (with-current-buffer buf (devsy-ui-refresh)))))
    (pop-to-buffer "*devsy-output*")))

(transient-define-prefix devsy-up-transient ()
  "Create or start a devsy/devpod workspace."
  ["Options"
   ("-p" "Provider" "--provider=")
   ("-i" "IDE" "--ide=" :init-value (lambda (obj) (oset obj value "none")))
   ("-d" "Detach" "--detach")
   ("-r" "Recreate" "--recreate")]
  ["Actions"
   ("u" "Create / Up workspace" devsy-ui--up-execute)])

(defun devsy-ui--confirm-git-sync-clean (workspace strategy)
  "When STRATEGY is `git-sync', check WORKSPACE for uncommitted changes.
Warns and prompts the user; aborts with `user-error' unless confirmed.
Returns non-nil if dirty state was explicitly approved."
  (when (eq strategy 'git-sync)
    (when-let* ((dirty (devsy-backend-workspace-dirty-status workspace)))
      (unless (yes-or-no-p
               (format "WARNING: `%s' has uncommitted changes:\n%s\nUncommitted files will NOT be pushed. Continue anyway? "
                       (devsy-workspace-id workspace) dirty))
        (user-error "Aborted git-sync due to uncommitted changes in `%s'"
                    (devsy-workspace-id workspace)))
      t)))

(defun devsy-ui--resolve-git-behind (workspace strategy)
  "When STRATEGY is `git-sync', check if WORKSPACE is behind upstream.
Prompts the user to choose `abort', `rebase', or `branch' if behind > 0."
  (if (not (eq strategy 'git-sync))
      'abort
    (let* ((div (devsy-backend-workspace-git-divergence workspace))
           (behind (or (plist-get div :behind) 0))
           (ahead (or (plist-get div :ahead) 0)))
      (if (<= behind 0)
          'abort
        (let ((choice
               (intern
                (completing-read
                 (format "Upstream is ahead of `%s' by %d commit(s) (local ahead %d). Action: "
                         (devsy-workspace-id workspace) behind ahead)
                 '("abort" "rebase" "branch") nil t nil nil "abort"))))
          (when (eq choice 'abort)
            (user-error "Aborted git-sync because upstream is ahead by %d commit(s)" behind))
          choice)))))

(defun devsy-ui--migrate-execute ()
  "Execute A -> B workspace migration asynchronously with confirmed cleanup."
  (interactive)
  (let* ((args (transient-args 'devsy-migrate-transient))
         (ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (provs (remove (devsy-workspace-provider ws)
                        (mapcar #'devsy-provider-name (devsy-backend-list-providers bk))))
         (target (completing-read (format "Migrate `%s' (%s) -> target provider: "
                                          (devsy-workspace-id ws)
                                          (devsy-workspace-provider ws))
                                  provs nil nil))
         (strategy (intern (or (transient-arg-value "--strategy=" args) "auto")))
         (remove-vols (member "--remove-volumes" args))
         (clean-snap (member "--cleanup-snapshot" args))
         (on-behind (progn
                      (devsy-ui--confirm-git-sync-clean ws strategy)
                      (devsy-ui--resolve-git-behind ws strategy)))
         (dash (current-buffer)))
    (when (string-empty-p target)
      (user-error "Target provider cannot be empty"))
    (message "Migrating `%s' -> `%s' in background (non-blocking)..."
             (devsy-workspace-id ws) target)
    (devsy-backend-migrate-workspace-async
     ws target
     :strategy strategy
     :on-behind on-behind
     :callback
     (lambda (ok res)
       (if (not ok)
           (message "Migration of `%s' -> `%s' failed; see *devsy-migrate:%s->%s*"
                    (devsy-workspace-id ws) target (devsy-workspace-id ws) target)
         (let ((snap-id (plist-get res :snapshot-id))
               (used (plist-get res :strategy)))
           (message "Migrated `%s' -> `%s' via %s" (devsy-workspace-id ws) target used)
           (when (buffer-live-p dash)
             (with-current-buffer dash (devsy-ui-refresh-async)))
           (run-with-idle-timer
            0.2 nil
            (lambda ()
              (when (yes-or-no-p
                     (format "Clean up old workspace `%s' on `%s' (volumes=%s%s) and TRAMP cache? "
                             (devsy-workspace-id ws)
                             (devsy-workspace-provider ws)
                             (if remove-vols "yes" "no")
                             (if (and clean-snap snap-id)
                                 (format ", snapshot=%s" snap-id)
                               "")))
                (devsy-tramp-cleanup-workspace ws)
                (devsy-backend-cleanup-workspace-async
                 ws remove-vols (and clean-snap snap-id)
                 (lambda (_ok2)
                   (when (buffer-live-p dash)
                     (with-current-buffer dash (devsy-ui-refresh-async)))
                   (message "Cleaned up old workspace `%s' and residual artifacts"
                            (devsy-workspace-id ws)))))))))))))

(transient-define-prefix devsy-migrate-transient ()
  "Migrate a workspace from Provider A to Provider B with sync & cleanup."
  ["Sync Strategy"
   ("-s" "Strategy (auto/snapshot/git-sync/recreate)" "--strategy="
    :choices ("auto" "snapshot" "git-sync" "recreate")
    :init-value (lambda (obj) (oset obj value "auto")))]
  ["Post-Migration Cleanup (Confirmed After Transfer)"
   ("-v" "Remove old workspace volumes (--remove-volumes)" "--remove-volumes")
   ("-c" "Delete temporary migration snapshot" "--cleanup-snapshot")]
  ["Execute"
   ("M" "Migrate workspace (A -> B)" devsy-ui--migrate-execute)])

(defun devsy-ui--copy-execute ()
  "Execute workspace copy asynchronously (source kept intact)."
  (interactive)
  (let* ((args (transient-args 'devsy-copy-transient))
         (ws (devsy-ui--require-workspace))
         (bk (devsy-workspace-backend ws))
         (src-id (devsy-workspace-id ws))
         (src-prov (devsy-workspace-provider ws))
         (provs (mapcar #'devsy-provider-name (devsy-backend-list-providers bk)))
         (target-prov (completing-read
                       (format "Copy `%s' to provider (default %s): " src-id src-prov)
                       provs nil nil nil nil src-prov))
         (default-new-id (if (string= target-prov src-prov)
                             (format "%s-copy" src-id)
                           (format "%s-%s" src-id target-prov)))
         (new-id (read-string "New workspace ID: " default-new-id))
         (strategy (intern (or (transient-arg-value "--strategy=" args) "auto")))
         (clean-snap (member "--cleanup-snapshot" args))
         (on-behind (progn
                      (devsy-ui--confirm-git-sync-clean ws strategy)
                      (devsy-ui--resolve-git-behind ws strategy)))
         (dash (current-buffer)))
    (message "Copying `%s' -> `%s' on `%s' in background..." src-id new-id target-prov)
    (devsy-backend-copy-workspace-async
     ws new-id
     :target-provider target-prov
     :strategy strategy
     :cleanup-snapshot clean-snap
     :on-behind on-behind
     :callback
     (lambda (ok res)
       (if (not ok)
           (message "Copy of `%s' failed; see *devsy-migrate:%s->%s*" src-id src-id target-prov)
         (when (buffer-live-p dash)
           (with-current-buffer dash (devsy-ui-refresh-async)))
         (message "Copied `%s' -> `%s' on `%s' via %s (source kept intact)"
                  src-id (plist-get res :target-id) target-prov (plist-get res :strategy)))))))

(transient-define-prefix devsy-copy-transient ()
  "Copy/clone a workspace to the same or another provider (keeps source intact)."
  ["Copy Strategy"
   ("-s" "Strategy (auto/snapshot/git-sync/recreate)" "--strategy="
    :choices ("auto" "snapshot" "git-sync" "recreate")
    :init-value (lambda (obj) (oset obj value "auto")))
   ("-c" "Delete temporary copy snapshot after restore" "--cleanup-snapshot")]
  ["Execute"
   ("Y" "Copy workspace" devsy-ui--copy-execute)])

(defun devsy-ui--cleanup-execute-flagged ()
  "Execute flagged deletions with Transient cleanup options."
  (interactive)
  (let ((args (transient-args 'devsy-cleanup-transient)))
    (devsy-ui-execute-marked (member "--force" args)
                             (member "--remove-volumes" args))))

(defun devsy-ui--cleanup-prune-stopped ()
  "Flag and immediately delete all stopped workspaces."
  (interactive)
  (let ((args (transient-args 'devsy-cleanup-transient)))
    (devsy-ui-flag-stopped-workspaces)
    (when (devsy-ui--flagged-ids ?D)
      (devsy-ui-execute-marked (member "--force" args)
                               (member "--remove-volumes" args)))))

(transient-define-prefix devsy-cleanup-transient ()
  "Clean up stopped or marked workspaces."
  ["Cleanup Flags"
   ("-f" "Force delete" "--force")
   ("-v" "Remove volumes (devsy)" "--remove-volumes")]
  ["Actions"
   ("s" "Flag all stopped workspaces (D)" devsy-ui-flag-stopped-workspaces)
   ("x" "Execute flagged deletions (D)" devsy-ui--cleanup-execute-flagged)
   ("P" "Prune all stopped workspaces now" devsy-ui--cleanup-prune-stopped)
   ("U" "Unmark all" devsy-ui-unmark-all)])

;;;###autoload (autoload 'devsy-dispatch "devsy-ui" nil t)
(transient-define-prefix devsy-dispatch ()
  "Main Transient command hub for `emacs-devsy.el'."
  [["Open (TRAMP)"
    ("o" "Open Dired (auto)" devsy-ui-act-primary)
    ("r" "Open via TRAMP-RPC" devsy-ui-open-rpc)
    ("h" "Open via SSH" devsy-ui-open-ssh)
    ("m" "Open via /devsy:" devsy-ui-open-method)
    ("p" "Project find-file" devsy-ui-open-project)
    ("t" "Terminal / Shell" devsy-ui-open-shell)
    ("w" "Copy TRAMP path" devsy-ui-copy-tramp-path)]
   ["Lifecycle"
    ("+" "Create / Up..." devsy-up-transient)
    ("D" "devcontainer.json..." devsy-devcontainer-transient)
    ("s" "Stop workspace" devsy-ui-stop-at-point)
    ("R" "Rebuild / Restore" devsy-ui-rebuild-at-point)
    ("F" "Forward port (-L)" devsy-ui-forward-port-at-point)
    ("N" "Rename workspace" devsy-ui-rename-at-point)
    ("l" "Logs (follow)" devsy-ui-logs-at-point)
    ("e" "Exec command" devsy-ui-exec-at-point)
    ("i" "Describe / Options" devsy-ui-describe-at-point)
    ("O" "Set provider/ctx option" devsy-ui-set-option)
    ("!" "Run custom action/CLI" devsy-ui-run-custom-command)
    ("g" "Refresh" devsy-ui-refresh-async)]
   ["Remote & Migrate"
    ("M" "Migrate (A -> B)..." devsy-migrate-transient)
    ("Y" "Copy / Clone..." devsy-copy-transient)
    ("S" "Create snapshot" devsy-ui-create-snapshot-at-point)
    ("P" "Switch provider" devsy-ui-switch-provider)
    ("C" "Switch context" devsy-ui-switch-context)
    ("T" "Switch TRAMP transport" devsy-ui-switch-transport)
    ("B" "Switch backend" devsy-ui-switch-backend)]
   ["Cleanup & Views"
    ("K" "Cleanup / Prune..." devsy-cleanup-transient)
    ("x" "Execute marks (D/*)" devsy-ui-execute-marked)
    ("1" "Workspaces" devsy-ui-view-workspaces)
    ("2" "Providers" devsy-ui-view-providers)
    ("3" "Contexts" devsy-ui-view-contexts)
    ("4" "Snapshots" devsy-ui-view-snapshots)
    ("b" "Toggle command bar" devsy-ui-toggle-command-bar)]])

;;;; Major Mode & Entrypoint

(defvar-keymap devsy-mode-map
  :doc "Keymap for `devsy-mode' dashboard."
  :parent tabulated-list-mode-map
  "RET" #'devsy-ui-act-primary
  "o" #'devsy-ui-act-primary
  "r" #'devsy-ui-open-rpc
  "h" #'devsy-ui-open-ssh
  "p" #'devsy-ui-open-project
  "t" #'devsy-ui-open-shell
  "w" #'devsy-ui-copy-tramp-path
  "+" #'devsy-up-transient
  "a" #'devsy-ui-add-provider
  "c" #'devsy-ui-create-item
  "D" #'devsy-devcontainer-transient
  "s" #'devsy-ui-stop-at-point
  "l" #'devsy-ui-logs-at-point
  "e" #'devsy-ui-exec-at-point
  "i" #'devsy-ui-describe-at-point
  "m" #'devsy-ui-mark
  "d" #'devsy-ui-flag-delete
  "u" #'devsy-ui-unmark
  "U" #'devsy-ui-unmark-all
  "x" #'devsy-ui-execute-marked
  "K" #'devsy-cleanup-transient
  "M" #'devsy-migrate-transient
  "Y" #'devsy-copy-transient
  "S" #'devsy-ui-create-snapshot-at-point
  "R" #'devsy-ui-rebuild-at-point
  "F" #'devsy-ui-forward-port-at-point
  "N" #'devsy-ui-rename-at-point
  "O" #'devsy-ui-set-option
  "!" #'devsy-ui-run-custom-command
  "P" #'devsy-ui-switch-provider
  "C" #'devsy-ui-switch-context
  "T" #'devsy-ui-switch-transport
  "B" #'devsy-ui-switch-backend
  "1" #'devsy-ui-view-workspaces
  "2" #'devsy-ui-view-providers
  "3" #'devsy-ui-view-contexts
  "4" #'devsy-ui-view-snapshots
  "TAB" #'devsy-ui-next-view
  "g" #'devsy-ui-refresh-async
  "?" #'devsy-dispatch
  "q" #'quit-window)

(define-derived-mode devsy-mode tabulated-list-mode "Devsy"
  "Major mode for managing devsy and devpod workspaces."
  (setq tabulated-list-padding 2)
  (hl-line-mode 1))

(defun devsy-ui--ensure-buffer (&optional context provider)
  "Return a `devsy-mode' dashboard buffer, isolated by CONTEXT and PROVIDER.
When both CONTEXT and PROVIDER are nil, reuse `*devsy*'; otherwise create
a dedicated session buffer `*devsy:<ctx>@<prov>*' with buffer-local scope."
  (let* ((buf-name (if (or context provider)
                       (format "*devsy:%s@%s*" (or context "default") (or provider "all"))
                     devsy-ui-buffer-name))
         (buf (get-buffer-create buf-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'devsy-mode)
        (devsy-mode))
      (when context (setq-local devsy-context-name context))
      (when provider (setq-local devsy-provider-name provider)))
    buf))

(provide 'devsy-ui)
;;; devsy-ui.el ends here
