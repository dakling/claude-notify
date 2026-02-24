#!/usr/bin/env bash
# claude-notify-hook.sh
# Bridge: Claude Code CLI Notification hook -> Emacs via emacsclient
# Reads JSON from stdin, passes to Emacs via server-eval-args-left (Emacs 30+)
# Called by Claude Code when a Notification event fires.
# MUST exit 0 always -- never block Claude Code.
set -euo pipefail

JSON=$(cat)

# Socket path is set by the install-hook command via environment variable
SOCKET="${CLAUDE_NOTIFY_EMACS_SOCKET:-server}"

emacsclient -s "$SOCKET" \
  --eval '(claude-notify--handle-hook (pop server-eval-args-left))' \
  "$JSON" \
  2>/dev/null || true

exit 0
