#!/usr/bin/env bash
# Retired (Pablo, 2026-12-12): does nothing. It used to add an Epoch project
# brief's possibly stale TODOs to the agent's context after a shell call read
# the brief. The Claude copy and its registration are gone.
#
# The registration in codex/hooks.json stays because Codex trusts a hook by
# its position there: removing it would shift redact-tool-output.py, which
# Codex would then silently skip until it is trusted again in every Codex
# home. Remove the registration and this file the next time hooks.json changes
# in a way that needs trusting anyway (as for load-elisp-after-edit.sh).
cat >/dev/null
exit 0
