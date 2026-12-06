#!/usr/bin/env bash
# Clean batch loading or ERT run of canonical Elisp.  A successful run
# records test evidence bound to the exact Elisp contents it covered.
# Usage: batch-test.sh [--worktree DIR] PACKAGE [ELISP-EXPRESSION...]
# --worktree DIR tests a linked Git worktree of the package's checkout
# instead of the checkout itself, and records evidence for DIR's contents.
# The private --ert mode shares source/dependency setup with elisp-ert.

set -euo pipefail

ERT_MODE=false
WORKTREE=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --ert) ERT_MODE=true; shift ;;
    --worktree)
      [ "$#" -ge 2 ] && [ -n "$2" ] || { echo "--worktree needs a directory" >&2; exit 2; }
      WORKTREE=$2; shift 2 ;;
    *) break ;;
  esac
done
if [ "$#" -lt 1 ] || { [ "$ERT_MODE" = true ] && { [ "$#" -lt 2 ] || [ "$#" -gt 3 ]; }; }; then
  echo "Usage: batch-test.sh [--worktree DIR] PACKAGE [ELISP-EXPRESSION...]" >&2
  exit 2
fi
IDENTIFIER=$1
shift
case "$IDENTIFIER" in
  *[!A-Za-z0-9+_.-]* | "") echo "Invalid package identifier" >&2; exit 2 ;;
esac
if [ "$ERT_MODE" = true ]; then
  TEST_FILE=$1
  TEST_NAME=${2:-}
  [ -f "$TEST_FILE" ] || { echo "Test file not found" >&2; exit 2; }
  case "$TEST_NAME" in
    *[!A-Za-z0-9+_./:-]*) echo "Invalid ERT test name" >&2; exit 2 ;;
  esac
fi

TOOL_ROOT=$(cd -- "$(dirname -- "$0")/../.." && pwd -P)
EVIDENCE="$TOOL_ROOT/claude/bin/elisp-evidence"
if ! RESOLUTION=$("$TOOL_ROOT/bin/elpaca-package-resolve" "$IDENTIFIER" 2>/dev/null); then
  echo "Cannot resolve the canonical package source" >&2
  exit 1
fi
if ! printf '%s' "$RESOLUTION" | jq -e '
  type == "object" and
  (.id | type == "string" and test("^[A-Za-z0-9+_.-]+$")) and
  ([.source, .repo] | all(.[]; type == "string" and startswith("/") and
    (test("[[:cntrl:]]") | not)))' >/dev/null; then
  echo "Invalid package resolution" >&2
  exit 1
fi
PACKAGE=$(printf '%s' "$RESOLUTION" | jq -er '.id')
SOURCE_DIR=$(printf '%s' "$RESOLUTION" | jq -er '.source')
SOURCE_REPO=$(printf '%s' "$RESOLUTION" | jq -er '.repo')
if [ ! -d "$SOURCE_DIR" ] || [ ! -d "$SOURCE_REPO" ]; then
  echo "Canonical package source is unavailable; refusing build-only fallback" >&2
  exit 1
fi
SOURCE_DIR=$(cd -- "$SOURCE_DIR" && pwd -P)
SOURCE_REPO=$(cd -- "$SOURCE_REPO" && pwd -P)
case "$SOURCE_DIR/" in
  "$SOURCE_REPO/"*) ;;
  *) echo "Canonical source is outside its repository" >&2; exit 1 ;;
esac

CANONICAL_DOTFILES=$(cd -- "${DOTFILES_ROOT:-$TOOL_ROOT}" && pwd -P)
# A dotfiles extras package's source is always emacs/extras, which the
# resolver found on disk; the running Emacs knows it only once the config
# has declared it, so a package's first commit must not need that.  Without
# an Elpaca entry, its own build is the one Elpaca would give it, excluded
# from the dependencies whether or not it exists.
EXTRAS_SOURCE=nil
if [ "$SOURCE_REPO" = "$CANONICAL_DOTFILES" ] &&
   [ "$SOURCE_DIR" = "$CANONICAL_DOTFILES/emacs/extras" ]; then
  EXTRAS_SOURCE="(decode-coding-string (base64-decode-string \"$(printf '%s' "$SOURCE_DIR" | base64 | tr -d '\n')\") 'utf-8)"
fi
# Query actual dependency locations, not a guessed profile filesystem layout.
QUERY="(progn (require 'json) (require 'seq)
  ;; elpaca-batch-context-v1
  (let* ((root (and (boundp 'elpaca-builds-directory) elpaca-builds-directory))
         (entry (and (fboundp 'elpaca-get) (elpaca-get '$PACKAGE)))
         (extras $EXTRAS_SOURCE)
         (source (or (and entry (or (elpaca<-source-dir entry) (elpaca-source-dir entry)))
                     extras))
         (build (or (and entry (elpaca<-build-dir entry))
                    (and extras root (expand-file-name \"$PACKAGE\" root)))))
    (unless (and root (not (file-remote-p root)) (file-directory-p root))
      (error \"No local Elpaca builds directory\"))
    (unless (and (or entry extras) (stringp source) (not (file-remote-p source))
                 (file-directory-p source) (stringp build)
                 (file-name-absolute-p build) (not (file-remote-p build)))
      (error \"Cannot identify package source and own build\"))
    (base64-encode-string
      (encode-coding-string
        (json-encode
          (list (cons 'id (symbol-name '$PACKAGE))
            (cons 'source (file-truename source))
            (cons 'builds (vconcat
            (mapcar #'file-truename
              (seq-filter #'file-directory-p
                (directory-files root t directory-files-no-dot-files-regexp)))))
            (cons 'package_build (file-truename build))
            ;; Libraries outside Elpaca, such as Homebrew's site-lisp
            ;; (mu4e), which -Q drops from the batch load path.
            (cons 'site (vconcat
              (mapcar #'file-truename
                (seq-filter
                  (lambda (dir)
                    (and (stringp dir) (not (file-remote-p dir))
                         (file-directory-p dir)
                         (not (file-in-directory-p dir root))
                         (not (file-in-directory-p dir lisp-directory))
                         (not (file-in-directory-p dir source))))
                  load-path))))))
        'utf-8) t)))"
if ! RAW_CONTEXT=$(timeout 10 emacsclient -e "$QUERY" 2>/dev/null); then
  echo "Cannot query active Elpaca dependency paths" >&2
  exit 1
fi
if ! CONTEXT=$(printf '%s' "$RAW_CONTEXT" | jq -er --arg id "$PACKAGE" '
  strings | @base64d | fromjson |
  select(type == "object" and .id == $id and
    (.source | type == "string" and startswith("/") and (test("[[:cntrl:]]") | not)) and
    (.builds | type == "array" and all(.[]; type == "string" and startswith("/") and
      (test("[[:cntrl:]]") | not))) and
    (.package_build | type == "string" and startswith("/") and
      (test("[[:cntrl:]]") | not)) and
    ((.site // []) | type == "array" and all(.[]; type == "string" and
      startswith("/") and (test("[[:cntrl:]]") | not))))'); then
  echo "Invalid Elpaca dependency metadata" >&2
  exit 1
fi
RUNTIME_SOURCE=$(printf '%s' "$CONTEXT" | jq -er '.source')
if ! RUNTIME_SOURCE=$(cd -- "$RUNTIME_SOURCE" && pwd -P); then
  echo "Active registry source is unavailable" >&2
  exit 1
fi
if { [ "$SOURCE_REPO" != "$CANONICAL_DOTFILES" ] ||
     [ "$SOURCE_DIR" != "$CANONICAL_DOTFILES/emacs/extras" ]; } &&
   [ "$RUNTIME_SOURCE" != "$SOURCE_DIR" ]; then
  echo "Registry source changed while resolving dependency paths" >&2
  exit 1
fi
# A linked worktree replaces the checkout only after the registry check
# above, so dependencies still come from the active registry.  It must share
# the checkout's Git repository; its own files are loaded and recorded.
if [ -n "$WORKTREE" ]; then
  if ! WORKTREE=$(cd -- "$WORKTREE" 2>/dev/null && pwd -P) ||
     [ "$(git -C "$WORKTREE" rev-parse --show-toplevel 2>/dev/null)" != "$WORKTREE" ]; then
    echo "--worktree must be the top level of a Git worktree" >&2
    exit 1
  fi
  common_dir() {
    (cd -- "$(git -C "$1" rev-parse --path-format=absolute --git-common-dir)" && pwd -P)
  }
  if [ "$(common_dir "$WORKTREE")" != "$(common_dir "$SOURCE_REPO")" ]; then
    echo "--worktree is not a worktree of $SOURCE_REPO" >&2
    exit 1
  fi
  SOURCE_DIR=$WORKTREE${SOURCE_DIR#"$SOURCE_REPO"}
  SOURCE_REPO=$WORKTREE
  if [ ! -d "$SOURCE_DIR" ]; then
    echo "Package source is missing from the worktree: $SOURCE_DIR" >&2
    exit 1
  fi
fi
# Exclude the package's own build entirely, not just its main library.
DEPENDENCIES=$(printf '%s' "$CONTEXT" | jq -c '
  .package_build as $own | [.builds[] | select(rtrimstr("/") != ($own // "" | rtrimstr("/")))]
    + (.site // [])')
DEPENDENCIES_B64=$(printf '%s' "$DEPENDENCIES" | base64 | tr -d '\n')
ARGS=(-Q --batch)
# Loading dependencies from source macroexpands them eagerly, which for
# large macros such as yaml.el's grammar exceeds the default nesting limit.
# It also runs macros that read the byte compiler's variables (plz.el's
# `plz--debug' reads `byte-compile-current-buffer'), and a batch Emacs 31
# does not load bytecomp by itself, so load it as an interactive session has.
ARGS+=(--eval "(progn (require 'json) (require 'bytecomp)
  (setq load-prefer-newer nil load-suffixes '(\".el\" \".elc\")
        max-lisp-eval-depth 10000)
  (setq load-path (append
    (json-parse-string
      (decode-coding-string (base64-decode-string \"$DEPENDENCIES_B64\") 'utf-8)
      :array-type 'list) load-path)))")
# An ERT file may require helpers that live beside it (test/NAME-helpers.el).
# Its directory is added first, so it ends up behind the package source and
# a test helper cannot shadow production code, yet ahead of the dependencies,
# so another package's same-named helper cannot replace it.
if [ "$ERT_MODE" = true ]; then
  TEST_DIR=$(cd -- "$(dirname -- "$TEST_FILE")" && pwd -P)
  if [ "$TEST_DIR" != "$SOURCE_DIR" ] && [ "$TEST_DIR" != "$SOURCE_DIR/lisp" ]; then
    TEST_DIR_B64=$(printf '%s' "$TEST_DIR" | base64 | tr -d '\n')
    ARGS+=(--eval "(add-to-list 'load-path (decode-coding-string (base64-decode-string \"$TEST_DIR_B64\") 'utf-8))")
  fi
fi
if [ -d "$SOURCE_DIR/lisp" ]; then
  LISP_DIR_B64=$(printf '%s' "$SOURCE_DIR/lisp" | base64 | tr -d '\n')
  ARGS+=(--eval "(add-to-list 'load-path (decode-coding-string (base64-decode-string \"$LISP_DIR_B64\") 'utf-8))")
fi
SOURCE_DIR_B64=$(printf '%s' "$SOURCE_DIR" | base64 | tr -d '\n')
ARGS+=(--eval "(add-to-list 'load-path (decode-coding-string (base64-decode-string \"$SOURCE_DIR_B64\") 'utf-8))")
REVISION_BEFORE=$("$EVIDENCE" snapshot "$SOURCE_REPO")

if [ "$ERT_MODE" = true ]; then
  ARGS+=(--eval "(require 'ert)" -l "$TEST_FILE")
  if [ -n "$TEST_NAME" ]; then
    ARGS+=(--eval "(ert-run-tests-batch-and-exit '$TEST_NAME)")
  else
    ARGS+=(-f ert-run-tests-batch-and-exit)
  fi
else
  CANDIDATES=()
  for candidate in "$SOURCE_DIR/$PACKAGE.el" "$SOURCE_DIR/lisp/$PACKAGE.el"; do
    [ ! -f "$candidate" ] || CANDIDATES+=("$candidate")
  done
  if [ "${#CANDIDATES[@]}" -ne 1 ]; then
    echo "Expected one canonical PACKAGE.el at the source root or lisp/; found ${#CANDIDATES[@]}" >&2
    exit 1
  fi
  SOURCE_FILE_B64=$(printf '%s' "${CANDIDATES[0]}" | base64 | tr -d '\n')
  ARGS+=(--eval "(load (decode-coding-string (base64-decode-string \"$SOURCE_FILE_B64\") 'utf-8) nil nil t)")
  ARGS+=(--eval "(require '$PACKAGE)")
  if [ "$#" -eq 0 ]; then
    ARGS+=(--eval "(message \"%s loaded successfully\" '$PACKAGE)")
  else
    for expression in "$@"; do ARGS+=(--eval "$expression"); done
  fi
fi

OUTPUT_FILE=$(mktemp "${TMPDIR:-/tmp}/batch-test.XXXXXX")
trap 'rm -f "$OUTPUT_FILE"' EXIT
set +e
emacs "${ARGS[@]}" >"$OUTPUT_FILE" 2>&1
STATUS=$?
set -e
sed -n '1,$p' "$OUTPUT_FILE"
[ "$STATUS" -eq 0 ] || exit "$STATUS"
if grep -qE 'newer than byte-compiled file|using older file' "$OUTPUT_FILE"; then
  echo "Batch runner rejected a stale-load warning" >&2
  exit 1
fi
# ERT exits 0 when the selector matches nothing or the file defines no
# tests; a run that tested nothing is not evidence.
if [ "$ERT_MODE" = true ] && ! grep -qE '^Ran [1-9][0-9]* tests?,' "$OUTPUT_FILE"; then
  echo "ERT ran no tests (empty test file or a selector that matches nothing); no evidence recorded" >&2
  exit 1
fi
# Evidence is recorded only for source that did not change during the run.
"$EVIDENCE" record-test "$SOURCE_REPO" "$IDENTIFIER" "$REVISION_BEFORE"
# A whole-file ERT run is also evidence for the test file itself, which
# the commit hook tracks under its own label.  A single selected test is not.
if [ "$ERT_MODE" = true ] && [ -z "$TEST_NAME" ]; then
  TEST_PATH=$(cd -- "$(dirname -- "$TEST_FILE")" && pwd -P)/$(basename -- "$TEST_FILE")
  case "$TEST_PATH" in
    "$SOURCE_REPO/"*)
      "$EVIDENCE" record-test "$SOURCE_REPO" "file:${TEST_PATH#"$SOURCE_REPO/"}" "$REVISION_BEFORE"
      ;;
  esac
fi
