#!/usr/bin/env bash
# Retired (Pablo, 2026-12-06): does nothing. It used to rebuild and reload an
# Elisp package after every edit, which loaded half-finished code into the
# running Emacs. Reloads now happen only after a commit, through
# elpaca-rebuild-wait and elisp-live-verify.
#
# The two registrations in codex/hooks.json stay because Codex trusts a hook by
# its position there: removing them would shift redact-tool-output.py and its
# neighbours, which Codex would then silently skip until they are trusted again
# in every Codex home. Remove the registrations and this file the next time
# hooks.json changes in a way that needs trusting anyway.
cat >/dev/null
exit 0
