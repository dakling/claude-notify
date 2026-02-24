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

(provide 'claude-notify)
;;; claude-notify.el ends here
