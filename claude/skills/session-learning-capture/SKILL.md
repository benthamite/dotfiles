---
name: session-learning-capture
description: Capture at most two reusable lessons from the current session as proposals in the dotfiles learning inbox. Use when explicitly requested or when the before-exit chain invokes it; do not implement the proposals, and do not treat a quoted prompt or a skill audit as a capture request.
---

# Session learning capture

Record what this session showed should change in Pablo's agent setup, so that
the same failure does not have to be met again. Most sessions teach nothing
new: writing no record is the normal outcome, and a padded inbox is the failure
this skill most needs to avoid.

Capture only proposes. Never edit the target, stage a patch or change a rule
from here. Pablo decides on proposals later, through the weekly digest and the
`learning-review` skill.

## What qualifies

A candidate is a change to something agents run on (an instruction file, skill,
hook, guard, script, tool, reference document or test) that would have
prevented a failure or friction observed in this session:

- an agent did the wrong thing and a rule, trigger or check would have stopped
  it;
- Pablo corrected the agent, or had to repeat himself;
- a tool, hook or guard blocked or slowed legitimate work;
- a document sent the agent the wrong way, or the needed fact was written
  nowhere;
- something was done by hand that a script should do.

Not candidates: a summary of the task, a fact about the project, a fix this
session already made and committed, a decision still waiting on Pablo (that
belongs in the session's log), general self-criticism, and a rule drawn from
one environment's accident.

Write at most two candidates, the two most valuable. Give each a value from 0
to 100: 80 and above for a failure that cost Pablo real time or risked harm,
or that plainly recurs; 60 to 79 for a substantial improvement to a workflow;
below 60 for narrow or minor friction. A candidate below 60 is recorded only
when its mechanism is already known (below), because then it is evidence of
recurrence. Otherwise drop it. The helper enforces both limits.

## Mechanisms

Each candidate names its mechanism: a short lowercase hyphenated slug for the
underlying cause, not for this session's instance of it
(`guard-blocks-quoted-prose`, not `commit-message-blocked-today`). Sessions
that name the same mechanism form one cluster, and a cluster's weight is how
many sessions reported it. That count is what brings a lesson to Pablo, so
reusing an existing slug matters more than wording a new one well.

The helper is `scripts/learning-record` in this skill's directory. Before
choosing a slug, search the known clusters with two or three keywords per
candidate:

```text
learning-record find WORD...
```

It prints each matching cluster's slug, state, session count, title and target.
If one describes the same cause, use its slug, and say in the candidate what
this occurrence adds. A cluster marked `implemented` or `rejected` still takes
new reports: a recurrence after a fix is the most useful record there is. Do
not read inbox files directly.

## Record format

One record per session:

```markdown
# Session learnings: TOOL SESSION-ID

Captured: YYYY-MM-DD
Project: the repository or project worked in
Coverage: complete, or partial with the reason (compacted, context only)

## Short title of the proposed change

**Mechanism:** slug
**Target:** the file, skill, hook or tool the change belongs in, or unknown
**Observed:** what happened, as facts; keep any inferred cause labelled as inferred
**Proposed change:** the edit, concretely enough to act on; a short diff sketch is welcome
**Evidence:** commits, commands, error text or Pablo's words that support it
**Value:** NN
```

Every field is required. Say what was observed, not what a test or the agent's
own claim suggests. Do not add other fields.

## What may be written

The inbox, `~/repos/dotfiles/.agent-learnings/inbox/`, is local and ignored by
Git. It still must not receive credentials, other people's personal data,
message or transcript excerpts, or an employer's or client's confidential
detail. State the lesson in general terms; if it cannot be stated without
that material, do not record it. Capture only from this session: do not read
other sessions' transcripts or logs to find more.

## Writing the record

1. Decide the candidates first. If none qualify, write nothing and say so.
2. The record key is `TOOL-SESSIONID`: `claude-` plus the full session ID
   (`CLAUDE_CODE_SESSION_ID`), or the tool's name and its own full session ID.
   Never a truncated ID. With no session ID, use `TOOL-ctx-YYYYMMDDHHMMSS` and
   mark the coverage as context only.
3. Write the draft with the file-writing tool in the session's scratch
   directory, never inside a repository.
4. Publish through the helper, invoked by its absolute path as a bare command,
   with no shell variables, pipes or chains around it (those cause a
   permission prompt):

   ```text
   learning-record publish KEY DRAFT
   ```

   - Exit 6: the draft breaks a rule above; the message says which. Fix the
     draft; do not work around the check.
   - Exit 4: this session already has a different record. Run
     `learning-record show KEY` (first line: its sha256), merge the earlier
     candidates with the new ones within the limit of two, and publish with
     `--expect-sha256 HASH`.
   - Exit 3: another run holds the lock. Stop; do not remove it.
   - After an error or timeout, run `show` before retrying; the write may have
     succeeded.
5. Finish with one or two lines: the candidates' titles and mechanisms, or
   that nothing qualified.
