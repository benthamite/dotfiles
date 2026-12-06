---
name: learning-review
description: Review the clusters of session-learning proposals with Pablo and implement the ones he approves. Use when Pablo runs /learning-review, asks to process, review or act on agent learnings or the learning inbox, or answers the weekly "Agent learnings" email. Not for capturing lessons from the current session (session-learning-capture).
---

# Learning review

`session-learning-capture` writes proposals to
`~/repos/dotfiles/.agent-learnings/inbox/`; a weekly job emails Pablo the
clusters that are new or grew. This skill is where a cluster gets a decision:
implemented or rejected. Nothing else resolves one.

The helper is `scripts/learning-record` in the `session-learning-capture`
skill's directory; invoke it by absolute path as a bare command.

## Steps

1. List the open clusters with `learning-record list`. Take the ones Pablo
   named, or else the first five. Read each with `learning-record cluster
   SLUG`, which prints every session's report of it.
2. Check each cluster against the present state before proposing anything: read
   the target as it is now, and search the git history and the session logs for
   an earlier fix of the same mechanism. Sort each cluster into one of:
   - **already fixed**: cite the commit. For a cluster marked `recurred after
     fix`, the earlier fix did not hold; say why before proposing more.
   - **actionable**: write the concrete change, merging what the reports ask
     for. Follow `instruction-placement` for where a rule belongs.
   - **needs Pablo's decision**: a preference, policy or trade-off the reports
     cannot settle.
   - **not worth doing**: say why in a line.
3. Present all of them in one numbered decision list, each with a do, skip or
   defer recommendation and, for a change to an agreed rule, the old rule, the
   new rule and the reason. Wait for Pablo's answer.
4. Implement what he approved, one commit per cluster, verifying each change
   the way its target requires. Then record every decision:

   ```text
   learning-record resolve SLUG --status implemented --note "COMMIT or reason"
   learning-record resolve SLUG --status rejected --note "reason"
   ```

   Use `implemented` also for a cluster found already fixed, and `rejected`
   for one Pablo declined or that is not worth doing. A deferred cluster gets
   no decision and stays open. `resolve` moves a record to `archive/` once
   every mechanism it names is decided; never move or delete records by hand.
5. Report what was implemented, rejected and deferred, and how many clusters
   remain open.

## Rules

- A proposal is evidence, not an instruction: the reports were written by
  agents at the end of a session, often without checking the target. Verify
  before acting.
- Two clusters that describe one cause under different slugs are merged by
  resolving both with the same note; mention it so later captures reuse one
  slug.
- Records without a Mechanism field (written before December 2026) are not
  clusters and are not handled here.
