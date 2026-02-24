;;; claude-notify.el --- macOS notifications for Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Dario Klingenberg
;; URL: https://github.com/dakling/claude-notify
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; claude-notify sends macOS system notifications when a Claude Code session
;; needs user input (e.g., permission prompts).  It integrates with Claude
;; Code CLI hooks to detect events and dispatches notifications via either
;; an async osascript subprocess (default, ~10ms) or the in-process
;; `ns-do-applescript' function (opt-in, ~700ms but attributed to Emacs in
;; System Settings).
;;
;; Usage:
;;   (claude-notify-mode 1)            ; Enable notifications globally
;;   (claude-notify-mode -1)           ; Disable notifications
;;
;; The notification pipeline is:
;;   Claude Code hook -> shell script -> emacsclient -> claude-notify--send

;;; Code:

(require 'json)

(defvar server-name)
(defvar server-socket-dir)

;;;; Customization

(defgroup claude-notify nil
  "macOS notifications for Claude Code sessions."
  :group 'tools
  :prefix "claude-notify-")

(defcustom claude-notify-backend 'osascript-async
  "Notification delivery backend.

`osascript-async' (default): Spawns an async osascript subprocess.
Fast (~10ms, non-blocking) but the notification is attributed to
Script Editor in System Settings > Notifications.

`ns-applescript': Calls `ns-do-applescript' in-process.
Slower (~700ms, blocks Emacs) but the notification is attributed to
Emacs in System Settings > Notifications.  Only available in NS
(Cocoa) builds of Emacs; falls back to osascript-async otherwise."
  :type '(choice (const :tag "osascript (async, recommended)" osascript-async)
                 (const :tag "ns-do-applescript (sync, in-process)" ns-applescript))
  :group 'claude-notify)

;;;; Minor Mode

;;;###autoload
(define-minor-mode claude-notify-mode
  "Global minor mode for Claude Code session notifications.

When enabled, macOS notifications fire when Claude Code needs input.
The mode variable `claude-notify-mode' gates notification dispatch:
notifications are only sent when this mode is active."
  :global t
  :group 'claude-notify
  :lighter " CN"
  (if claude-notify-mode
      (message "claude-notify: notifications enabled")
    (message "claude-notify: notifications disabled")))

;;;; AppleScript Helpers

(defun claude-notify--applescript-quote (str)
  "Quote STR for use in an AppleScript expression.
Escapes backslashes and double quotes, then wraps in double quotes."
  (concat "\""
          (replace-regexp-in-string
           "\\\\" "\\\\\\\\"
           (replace-regexp-in-string
            "\"" "\\\\\""
            (or str "")))
          "\""))

;;;; Notification Backends

(defun claude-notify--send-osascript-async (title subtitle body)
  "Send a macOS notification asynchronously via osascript.

TITLE is the notification title.
SUBTITLE is shown below the title.
BODY is the notification message text.

This is the default backend.  It spawns an osascript subprocess
which returns in ~10ms without blocking Emacs."
  (let ((script (format "display notification %s with title %s subtitle %s"
                        (claude-notify--applescript-quote (or body ""))
                        (claude-notify--applescript-quote (or title "Claude Code"))
                        (claude-notify--applescript-quote (or subtitle "")))))
    (start-process "claude-notify" nil "osascript" "-e" script)))

(defun claude-notify--send-ns-applescript (title subtitle body)
  "Send a macOS notification via `ns-do-applescript'.

TITLE is the notification title.
SUBTITLE is shown below the title.
BODY is the notification message text.

This is the opt-in synchronous backend.  It calls `ns-do-applescript'
in-process (~700ms, blocks Emacs) but the notification is attributed
to Emacs in System Settings > Notifications."
  (condition-case err
      (let ((script (format "display notification %s with title %s subtitle %s"
                            (claude-notify--applescript-quote (or body ""))
                            (claude-notify--applescript-quote (or title "Claude Code"))
                            (claude-notify--applescript-quote (or subtitle "")))))
        (ns-do-applescript script))
    (void-function
     (message "claude-notify: ns-do-applescript not available, falling back to osascript")
     (claude-notify--send-osascript-async title subtitle body))
    (error
     (message "claude-notify: ns-do-applescript error: %S" err))))

;;;; Dispatch

(defun claude-notify--send (title subtitle body)
  "Send a macOS notification using the configured backend.

TITLE is the notification title.
SUBTITLE is shown below the title.
BODY is the notification message text.

Dispatches to the backend selected by `claude-notify-backend'.
If `ns-applescript' is selected but `ns-do-applescript' is not
available (non-NS build), falls back to `osascript-async'."
  (pcase claude-notify-backend
    ('osascript-async
     (claude-notify--send-osascript-async title subtitle body))
    ('ns-applescript
     (if (fboundp 'ns-do-applescript)
         (claude-notify--send-ns-applescript title subtitle body)
       (claude-notify--send-osascript-async title subtitle body)))))

;;;; Hook Handler

(defun claude-notify--handle-hook (json-string)
  "Handle a Claude Code CLI hook event.
JSON-STRING is the raw JSON payload from the hook's stdin,
passed via `server-eval-args-left' by the hook shell script.

This function is the emacsclient entry point.  It guards on
`claude-notify-mode' and wraps all processing in `condition-case'
to ensure errors never propagate back to the hook script."
  (when (and claude-notify-mode
             json-string
             (not (string-empty-p json-string)))
    (condition-case err
        (let* ((data (json-parse-string json-string :object-type 'alist))
               (notification-type (alist-get 'notification_type data))
               (cwd (alist-get 'cwd data))
               (session-id (alist-get 'session_id data))
               (message (alist-get 'message data))
               (title (alist-get 'title data))
               (project-name (when cwd
                               (file-name-nondirectory
                                (directory-file-name cwd)))))
          (claude-notify--dispatch notification-type project-name
                                    session-id message title))
      (error
       (message "claude-notify: error handling hook: %S" err)))))

(defun claude-notify--dispatch (notification-type project-name _session-id message title)
  "Route a Claude Code hook event by NOTIFICATION-TYPE.
PROJECT-NAME is derived from the cwd field.
_SESSION-ID identifies the Claude Code session (reserved for Phase 3).
MESSAGE is the notification message text.
TITLE is the notification title from the JSON payload.

In Phase 1, only `permission_prompt' events produce a notification.
Other notification types are silently ignored (Phase 3 will add more)."
  (pcase notification-type
    ("permission_prompt"
     (claude-notify--send
      (or title "Claude Code")
      (or project-name "Unknown project")
      (or message "Permission needed")))
    (_ nil)))

;;;; Settings.json Helpers

(defun claude-notify--read-settings ()
  "Read and parse ~/.claude/settings.json.
Returns a hash-table (for mutability with `puthash'), or a new
empty hash-table if the file does not exist."
  (let ((file (expand-file-name "~/.claude/settings.json")))
    (if (file-exists-p file)
        (json-parse-string
         (with-temp-buffer
           (insert-file-contents file)
           (buffer-string))
         :object-type 'hash-table
         :null-object :null)
      (make-hash-table :test 'equal))))

(defun claude-notify--write-settings (settings)
  "Write SETTINGS hash-table to ~/.claude/settings.json.
Creates a backup of the existing file before writing.
Pretty-prints the JSON output for readability."
  (let* ((file (expand-file-name "~/.claude/settings.json"))
         (json-str (json-serialize settings :null-object :null)))
    ;; Backup existing file
    (when (file-exists-p file)
      (copy-file file (concat file ".bak") t))
    ;; Write pretty-printed JSON
    (with-temp-file file
      (insert json-str)
      (json-pretty-print-buffer))))

;;;; Hook Installation

;;;###autoload
(defun claude-notify-install-hook ()
  "Install the Claude Code Notification hook in ~/.claude/settings.json.
Adds a Notification hook entry that calls the claude-notify bridge
script when Claude Code fires `permission_prompt' events.

The hook command includes the current Emacs server socket path so
the script can connect to this specific Emacs instance.  Re-run
this command after changing `server-name' or `server-socket-dir'.

Creates a backup at ~/.claude/settings.json.bak before writing.
Existing hooks and settings are preserved."
  (interactive)
  (require 'server)
  (let* (;; Locate the hook script
         (lib-dir (file-name-directory
                   (or (locate-library "claude-notify")
                       load-file-name
                       (buffer-file-name)
                       (user-error "claude-notify: cannot locate package directory"))))
         (script-path (expand-file-name "bin/claude-notify-hook.sh" lib-dir))
         (_ (unless (file-exists-p script-path)
              (user-error "claude-notify: hook script not found at %s" script-path)))
         ;; Determine Emacs server socket path
         (socket-path (expand-file-name server-name server-socket-dir))
         ;; Build the hook command string
         (hook-command (format "CLAUDE_NOTIFY_EMACS_SOCKET=%s %s"
                               (shell-quote-argument socket-path)
                               (shell-quote-argument script-path)))
         ;; Read existing settings
         (settings (claude-notify--read-settings))
         ;; Get or create hooks hash-table
         (hooks (or (gethash "hooks" settings)
                    (let ((h (make-hash-table :test 'equal)))
                      (puthash "hooks" h settings)
                      h)))
         ;; Get or create Notification array (vector)
         (notification-hooks (gethash "Notification" hooks))
         ;; Build the new entry as hash-tables (for json-serialize)
         (inner-hook (let ((h (make-hash-table :test 'equal)))
                       (puthash "type" "command" h)
                       (puthash "command" hook-command h)
                       (puthash "timeout" 5 h)
                       h))
         (new-entry (let ((h (make-hash-table :test 'equal)))
                      (puthash "matcher" "permission_prompt" h)
                      (puthash "hooks" (vector inner-hook) h)
                      h)))
    ;; Merge: check if claude-notify entry already exists
    (if (and notification-hooks (> (length notification-hooks) 0))
        (let ((found nil)
              (hooks-list (append notification-hooks nil))) ; vector -> list
          (setq hooks-list
                (mapcar (lambda (entry)
                          (let* ((entry-hooks (gethash "hooks" entry))
                                 (has-our-cmd
                                  (and entry-hooks
                                       (seq-some
                                        (lambda (h)
                                          (let ((cmd (gethash "command" h)))
                                            (and cmd
                                                 (string-match-p "claude-notify-hook\\.sh" cmd))))
                                        entry-hooks))))
                            (if has-our-cmd
                                (progn (setq found t) new-entry)
                              entry)))
                        hooks-list))
          (unless found
            (setq hooks-list (append hooks-list (list new-entry))))
          (puthash "Notification" (vconcat hooks-list) hooks))
      ;; No existing Notification hooks -- create the array
      (puthash "Notification" (vector new-entry) hooks))
    ;; Ensure script is executable
    (set-file-modes script-path #o755)
    ;; Write settings back
    (claude-notify--write-settings settings)
    ;; Enable the mode
    (claude-notify-mode 1)
    (message "claude-notify: hook installed in ~/.claude/settings.json")))

(provide 'claude-notify)
;;; claude-notify.el ends here
