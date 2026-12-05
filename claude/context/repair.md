# Repairing Pablo's automations

Alerts for a failure follow `alerting.md`, when a job runs `scheduling.md`, where an always-on service runs `hosting.md`. This note covers what happens after a job fails.

Principle (Pablo, 2026-12-05): a failed automation is first handled by a watchdog that tries to diagnose and fix it without Pablo, and every scheduled or always-on job is either covered by one or carries a written, dated opt-out. Pablo is never the relay who pastes a failure email into an agent session. Until 5 Dec 2026 he was: the personal watchdog handled 5 of 49 launchd jobs, because a job was covered only if someone listed it by hand and nothing required that.

## The standard

One design, taken from Epoch's alert-responder (`~/repos/epoch/alert-responder/README.md`), which every watchdog meets or lists its gaps against under "Instances":

1. **Maintainer context.** The repair session works in the failing project's checkout with what a maintainer's session there would have: its instructions, logs, network, and a way to reproduce the failure.
2. **Fix, then prove.** A fix counts only when a later real run that contains it succeeds.
3. **One decision list.** What needs Pablo arrives once, as one numbered list of decisions, each with a recommendation.
4. **Nothing fails silently.** A coverage check finds every job the watchdog does not cover and every failed run that alerted nowhere. Coverage is the default; an opt-out names its reason, who decided and a review date, and stops applying after that date.
5. **Self-monitoring.** The watchdog's own failure, and an incident it lost, are reported through the shared alert service.
6. **One incident per failure.** Repeats attach to the open incident; several jobs failing from one cause (an overloaded Mac) are one incident.

Mechanical conditions never reach a session or Pablo: a retry, a wait for the network, a reload of a job whose committed code changed are done by code (first instance: the launchd monitor's `code-drift` reload, 2026-12-05).

## Which watchdog

By where the job runs, never a new one per project:

- **launchd jobs on the Mac**: the personal responder, `com.stafforini.launchd-responder` (`~/repos/launchd/README.md`, "Self-Healing Responder").
- **Forethought's GitHub workflows**: the ph-ps watchdog (`~/repos/forethought/ph-ps/infra/watchdog/README.md`), shared with Peter; changes to it are proposals to him.
- **Epoch's automations**: Epoch's alert-responder.
- **Pablo's personal GitHub workflows**: none yet (TODO); until one exists their failures only alert, through `alerting.md`.

## Where a new job runs

Decide before writing it, and record the answer where the job is registered. A job stays on the Mac only if one of these holds; otherwise it is a GitHub workflow:

1. the Mac, its apps or what Pablo does on it is the subject (Emacs server, Time Machine, screenshots);
2. its data exists only on the Mac;
3. it drives a logged-in app there;
4. its access is tied to the device or the home network;
5. its result must land on the Mac.

Reasons 2 to 5 are often accidents of how a job was first written; say which reason applies, so it can be revisited. The 49 jobs of 5 Dec 2026 are classified in `~/repos/launchd/plans/2026-12-05-job-placement.md` (30 Mac, 12 that a second always-on Mac could take, 7 movable to GitHub). A second Mac was considered and not bought (2026-12-05).

## Unattended sessions on the Mac

A repair session on the Mac runs as Pablo with nobody watching, on input (a failure log) that may carry text from the web or from mail. A CI runner is disposable and holds a few scoped secrets; the Mac holds everything. So Mac sessions do not get the access Pablo's own sessions have. Chosen level (2026-12-05, the recommended option; not yet built, the responder still runs the stricter sandbox): the repository's instructions apply, the network is readable, a trusted probe reruns the failing step with real credentials and returns redacted output; credentials stay unreadable, and a fix is deployed only by the responder after its checks.

## Adding or changing a job

1. Decide where it runs (above), then `hosting.md` if it is always-on.
2. Register it: a launchd job only through `~/repos/launchd/bin/launchd-install.py`.
3. Give it its alert route (`alerting.md`) and, if it must run on time, a second trigger (`scheduling.md`).
4. Confirm its watchdog covers it, or record the opt-out.
5. Retire a job with `launchd-retire.py`; remove its monitor in the alert service too.

## Instances

- Personal responder: meets 2, 5 and most of 6. The coverage check of 4 is in place since 2026-12-05 (`~/repos/launchd/responder/coverage.py`, run by the audit, the installer and the repository's pre-commit hook), so no job can be registered uncovered; 44 jobs carry the baseline opt-out "not yet onboarded", due 2027-01-31. Not yet (TODO; plan and its review in `~/repos/launchd/plans/2026-12-05-responder-covers-every-job.md`): onboarding those 44, 1 (sessions are sandboxed without network or project instructions), 3 (email with decisions, no reply path), grouping of simultaneous failures.
- ph-ps watchdog (audited from its code on 2026-12-05): meets 1 and 5, and most of 4 (`scripts/check-automations` fails a push that adds an unregistered workflow). Gaps (TODO, proposal to Peter drafted in `~/repos/launchd/plans/2026-12-05-peter-watchdog-proposal.md`, not sent): 2, "Verified" is not tied to the fix commit, which is stored and never compared; 3, a needs-human reply is free text and only `retry` and `close` are accepted; 6, only an exhausted Anthropic spend limit is grouped; 4, cancelled runs open no incident and reconcile looks back one day. It does some things better than the reference, worth adopting elsewhere: per-workflow rules for which success covers a failure, coverage enforced before merge, a session that never holds a write token.
- Epoch's alert-responder: the reference.
- Personal GitHub workflows (The Hinge's daily issue, stafforini.com's filing watcher): alert only (TODO).
- To move to GitHub (TODO): the seven jobs marked A in the placement table.
