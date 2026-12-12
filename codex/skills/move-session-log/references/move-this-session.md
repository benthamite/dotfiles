# Move the current session to another directory

Use this when the user tells a live session to move itself, as in “move this
session to `~/repos/dotfiles/agents`”. Three sessions take part:

- the **source**: the session the user asked, which ends up closed;
- the **helper**: a new session in the destination that does the move;
- the **resumed** session: the source's conversation, reopened in the
  destination, which carries on.

A session cannot move its own transcript while it is running, so the source
only prepares and hands over; the helper does the move once the source has
closed. Each session closes itself, with the timer under “Closing a session”
below, once its last reply has ended: no session kills another, which the
auto-mode safety check rightly refuses as destructive. This file serves Claude
and Codex alike.

| | Claude | Codex |
|---|---|---|
| backend | `claude-code` | `codex` |
| session id | `$CLAUDE_CODE_SESSION_ID` | `$CODEX_THREAD_ID` |
| buffer | `$CLAUDE_BUFFER_NAME` | `$CODEX_BUFFER_NAME` |
| store variable | `CLAUDE_CONFIG_DIR` | `CODEX_HOME` |
| apply flags | `--offline --backup-dir DIR` | `--backup-dir DIR` |

`AGENT_SEND` is `~/repos/dotfiles/bin/agent-send`. `SKILL_DIR` is this skill's
directory. Run every Emacs Lisp form below with `emacsclient --eval`.

## In the source session

1. **Resolve the move.** The destination must be an existing absolute
   directory; expand `~` and relative paths, and ask only if the user's words
   fit more than one. Read the session id and buffer from the table. Read the
   source's account from its buffer:

   ```elisp
   (with-current-buffer "SOURCE-BUFFER"
     (format "%S" (list (agent-session-account agent--session)
                        (agent-session-instance agent--session))))
   ```

   and its store from the store variable. The helper and the resumed session
   use this account, not the one the destination would resolve to: a
   different account is a different store, and this skill never moves a
   session between stores. If the destination is the source's own
   directory, say so and stop.
2. **Finish first.** Complete the work owed to the user, then make sure
   nothing of this session is still running: background shell tasks,
   subagents, monitors, workflows, scheduled wake-ups. Wait for each or stop
   the ones you started; never leave one to die with the session. Work the
   user still owes an answer on is not a blocker: the resumed session keeps
   the whole conversation.
3. **Preview.** Run the dry-run import for this session into the
   destination, with the store variable set to the source's store:

   ```bash
   python3 "$SKILL_DIR/scripts/move_session_log.py" --dry-run --project "$DEST" "$SESSION_ID"
   ```

   A refusal here stops the move; report it to the user instead of handing
   over.
4. **Start the helper** in the destination, with the source's backend and
   account, an instance named `move-` plus the first 8 characters of the
   session id, and no window:

   ```elisp
   (save-window-excursion
     (let ((display-buffer-overriding-action
            '(display-buffer-no-window (allow-no-window . t)))
           (default-directory "DEST/"))
       (buffer-name
        (agent-start-session
         (agent-session-create
          :backend 'BACKEND :account "ACCOUNT"
          :directory default-directory :instance "move-XXXXXXXX")))))
   ```

5. **Brief the helper.** Write the prompt below, filled in, to a mode-0600
   file and send it with `"$AGENT_SEND" --wait 60 'HELPER-BUFFER' < FILE`.
   Delete the file once it reports “delivered”. If it does not, kill the
   helper buffer, keep the source open and tell the user.
6. **Close.** As your last tool call, arm the closing timer below with your
   own buffer name and session id. Then end with a reply of one or two lines
   saying that the session is moving to the destination, naming the helper's
   buffer. Do nothing after it. The timer closes this buffer once that reply
   has ended, and the helper is waiting for the buffer to go.

The helper's prompt (agent-send adds the header saying it is from another
session):

```text
The user asked session SESSION_ID (buffer SOURCE-BUFFER, BACKEND, account
ACCOUNT, store STORE) to move itself from SOURCE_DIR to DEST at DATE-TIME.
You are the helper that does the move. Follow "In the helper session" in
SKILL_DIR/references/move-this-session.md with these values:
source buffer SOURCE-BUFFER, session id SESSION_ID, source directory
SOURCE_DIR, destination DEST, store variable VAR=STORE, source instance
INSTANCE, backup directory ~/.local/state/move-session-log/DATE-XXXXXXXX,
your own buffer HELPER-BUFFER. The user approved the move itself, not
anything beyond it. The dry run already passed in the source.
```

## In the helper session

1. **Wait for the source to close itself.** Poll `"$AGENT_SEND" --list`
   every 15 seconds, in a background loop or monitor rather than a sleeping
   foreground command, until the session id is no longer listed. Never kill
   the source yourself. If it is still listed after 30 minutes, tell the user
   in this buffer and stop.
2. **Take the source's window.** The source's timer recorded the window that
   showed it, if any:

   ```elisp
   (let ((key (intern "SESSION_ID")))
     (prog1 (get 'move-session-log-window key)
       (put 'move-session-log-window key nil)))
   ```

   Keep a live window it returns for step 5.
3. **Move it.** With the store variable set to the source's store, run the
   dry run again, then apply into the backup directory you were given:

   ```bash
   python3 "$SKILL_DIR/scripts/move_session_log.py" --dry-run --project "$DEST" "$SESSION_ID"
   python3 "$SKILL_DIR/scripts/move_session_log.py" APPLY-FLAGS "$BACKUP_DIR" --project "$DEST" "$SESSION_ID"
   ```

   Then verify as the main skill says, under “Verify”.
4. **If the move fails**, do not try another way. Reopen the session in
   SOURCE_DIR as in step 5, with a first message that says the move to DEST
   failed, quotes the refusal, names the backup directory, and asks it to
   tell the user. Then go on to step 6.
5. **Reopen the session in the destination**, under the source's instance
   name (or `moved` if a live session in DEST holds it), with the source's
   account, and put it in the window from step 2 if there was one:

   ```elisp
   (let* ((default-directory "DEST/")
          (buffer
           (save-window-excursion
             (let ((display-buffer-overriding-action
                    '(display-buffer-no-window (allow-no-window . t))))
               (agent-start-session
                (agent-session-create
                 :backend 'BACKEND :account "ACCOUNT"
                 :directory default-directory :instance "INSTANCE")
                :resume-id "SESSION_ID"
                :initial-prompt "FIRST MESSAGE")))))
     ;; when step 2 returned a window:
     ;; (set-window-buffer WINDOW buffer)
     (buffer-name buffer))
   ```

   The first message is not wrapped by agent-send, so it names its sender:

   ```text
   [From the move-session helper, not typed by the user] At the user's
   request this session moved from SOURCE_DIR to DEST; it now runs there.
   Files and paths under SOURCE_DIR are unchanged. Backup of the original
   history: BACKUP_DIR. Verified: WHAT YOU CHECKED. Continue from where you
   were before the move. If the last request was already answered, tell the
   user in one line that the move is done and wait for them.
   ```

   Confirm that `--list` shows the session id in a buffer whose directory is
   DEST, and that the session's transcript recorded the first message.
6. **Close yourself.** As your last tool call, arm the closing timer below
   with your own buffer name and session id, then end with a one-line reply.
   Everything the user needs is in the resumed session's first message;
   nothing should depend on this buffer's last reply.

## Closing a session

A session closes itself by arming this timer as its last tool call and then
ending its turn. Every 5 seconds the timer checks the buffer; once the turn
has ended (display state `waiting`, which a session that runs no further tool
calls reaches only when its reply is done), it records the window showing the
buffer and kills it. Fill in BUFFER and SESSION_ID with your own:

```elisp
(let (timer)
  (setq timer
        (run-at-time
         10 5
         (lambda ()
           (let ((buffer (get-buffer "BUFFER")))
             (cond ((not buffer) (cancel-timer timer))
                   ((eq (agent-session-display-state buffer) 'waiting)
                    (cancel-timer timer)
                    (put 'move-session-log-window (intern "SESSION_ID")
                         (get-buffer-window buffer t))
                    (with-current-buffer buffer
                      (agent-kill-session-buffer))))))))
  t)
```
