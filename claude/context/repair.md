# Repairing Pablo's automations

Alerts for a failure follow `alerting.md`, when a job runs `scheduling.md`, where a job runs `hosting.md`. This note covers what happens after a job fails.

Principle (Pablo, 2026-12-05): a failed automation is first handled by a watchdog that tries to diagnose and fix it without Pablo, and every scheduled or always-on job is either covered by one or carries a written, dated opt-out. Pablo is never the relay who pastes a failure email into an agent session. Until 5 Dec 2026 he was: the personal watchdog handled 5 of 49 launchd jobs, because a job was covered only if someone listed it by hand and nothing required that.

## The standard

One design, taken from Epoch's alert-responder (`~/repos/epoch/alert-responder/README.md`), which every watchdog meets or lists its gaps against under "Instances":

1. **Maintainer context.** The repair session works in the failing project's checkout with what a maintainer's session there would have: its instructions, logs, network, and a way to reproduce the failure.
2. **Fix, then prove.** A fix counts only when a later real run that contains it succeeds.
3. **One decision list.** What needs Pablo arrives once, as one numbered list of decisions, each with a recommendation.
4. **Nothing fails silently.** A coverage check finds every job the watchdog does not cover and every failed run that alerted nowhere. Coverage is the default; an opt-out names its reason, who decided and a review date, and stops applying after that date.
5. **Self-monitoring.** The watchdog's own failure, and an incident it lost, are reported through the shared alert service.
6. **One incident per failure.** Repeats attach to the open incident; several jobs failing from one cause (an overloaded Mac) are one incident.

Mechanical conditions never reach a session or Pablo: a retry, a wait for the network, a reload of a job whose committed code changed are done by code (first instance: the launchd monitor's `code-drift` reload, 2026-12-05). A push rejected because the remote moved is one: the job fetches and integrates the remote by code when git can do so without a conflict, pushes, and reports only a conflict, which needs a person; it never force-pushes (instances: FIAS's treasury updater, which rebases its machine-only checkout; dotfiles `bin/midnight-repo-sync`, which merges, since the repositories it syncs are shared with people, 2026-12-07). So is a responder whose own code changed: it restarts itself once idle and the change is committed, and mails only if restarting fails (2026-12-07).

## Which watchdog

By where the job runs, never a new one per project:

- **launchd jobs on the Mac**: the personal responder, `com.stafforini.launchd-responder` (`~/repos/launchd/README.md`, "Self-Healing Responder").
- **Forethought's GitHub workflows**: the ph-ps watchdog (`~/repos/forethought/ph-ps/infra/watchdog/README.md`), shared with Peter. We change it ourselves in ph-ps like any other code, without proposing it to him first (Pablo, 2026-12-07); check its recent commits before changing it, so as not to collide with his work.
- **Epoch's automations**: Epoch's alert-responder.
- **Pablo's personal GitHub workflows**: none yet (TODO); until one exists their failures only alert, through `alerting.md`.
- **Jobs Emacs schedules** (`midnight-hook`, recurring and idle timers): the personal responder, which diagnoses them but deploys no fix, since no run could confirm one in the running Emacs (Pablo, 2026-12-08: failures go to the responder first, and he hears only of what needs him). Each runs through dotfiles `simple-extras-run-scheduled-job` (`simple-extras-call-verbosely-in-background` in `midnight-hook`), which catches an error or quit the job signals and records it in `~/.local/state/emacs-scheduled-jobs/failures.jsonl`. The 07:00 launchd audit turns each job that failed in the last 26 hours into a finding, `emacs.JOB`, for the responder (`~/repos/launchd/responder/emacs_jobs.py`; the `emacs_jobs` block of its `registry/jobs.json` lists the jobs whose failure counts only when it repeats and those that go to the weekly digest). The hook's last step sends the heartbeat of the monitor `emacs-scheduled-jobs` (stale after 27 h, withheld when a failure could not be recorded). Never email such a failure directly. Covered: every `midnight-hook` step (saving buffers, `clean-buffer-list`, reaping server clients, ledger coin prices and commodities, the repository sync, org-roam DB sync, org-id locations, `el-patch-validate-all`, the agenda, mu4e mail, org-gcal, elfeed); the timers for Forge notifications, Tlön issues, Epoch Forge topics, elfeed (each also gated on reachability), org-roam's DB sync, tlon-db's `db.bib` refresh and the ebib PDF queue's drain. The repository sync records each failed repository itself, in the same file (`midnight-repo-sync`). A failure that arrives later in a callback is reported where it ends, under the job named by `simple-extras-scheduled-job-current`: Forge fetches (ghub's GraphQL failure point, a labeled advice in `forge-extras`), org-gcal's sync chain, the all-mail and ledger processes' exit status, the PDF queue's attach-errors; elfeed reports a feed that fails every update for a day (weekly digest). Packages that schedule their own work report through a `*-failure-functions` hook that `config.org` connects to the same route: org-linear's sync, wikipedia-auto-update, Signal contacts (`sgn`), agent-auto, Epoch's and Tlön's Forge pulls, and Protean's task sync, archiving, doctor and inbox (its unreadable roots and Contacts import are left to Protean's own heartbeat). Reporting by other means: the timer sweep (`emacs-server-watchdog`, launchd), the ActivityWatch watcher (`time-tracker-sources`).

## Where a new job runs

Decide before writing it, and record the answer where the job is registered. `hosting.md` decides it: an organization's service runs on that organization's server, and a job that needs Pablo's personal credentials stays on the Mac. Any other job stays on the Mac only if one of these holds; otherwise it is a GitHub workflow:

1. the Mac, its apps or what Pablo does on it is the subject (Emacs server, Time Machine, screenshots);
2. its data exists only on the Mac;
3. it drives a logged-in app there;
4. its access is tied to the device or the home network;
5. its result must land on the Mac.

Reasons 2 to 5 are often accidents of how a job was first written; say which reason applies, so it can be revisited. The 49 jobs of 5 Dec 2026 are classified in `~/repos/launchd/plans/2026-12-05-job-placement.md` (30 Mac, 12 that a second always-on Mac could take, 7 movable to GitHub). A second Mac was considered and not bought (2026-12-05).

## Unattended sessions on the Mac

A repair session on the Mac runs as Pablo with nobody watching, on input (a failure log) that may carry text from the web or from mail. A CI runner is disposable and holds a few scoped secrets; the Mac holds everything. So Mac sessions do not get the access Pablo's own sessions have. Built on 2026-12-06 (`~/repos/launchd/README.md`, "Session access"), after three adversarial reviews:

- **Reads by allow list.** A session reads only its incident: a one-commit copy of the job's repositories, its work directory, the job's declared logs and state, and a minimal system list. Each declared repository states its private paths, which stay denied. If the list cannot be built, no session starts and the incident goes to Pablo. Never replace this with a deny list.
- **Nothing of Pablo's Claude configuration is loaded**, the session runs only on the CLI build the confinement drill passed, and no process outlives it.
- **Fixes by allow list.** A fix may touch only the failing job's declared `code` paths; a job without a narrow `code` is diagnose-only.
- **Held by default** (Pablo, 2026-12-06): a fix that passes the checks is deployed, and a daemon restarted for it, only after Pablo approves it with `bin/launchd-fix approve INCIDENT`; the email shows the diff. A job deploys by itself only when its registry entry says `deploy: auto`. Reason: nearly every job takes outside text as input, and an injected session's fix would otherwise run as Pablo before he saw it.

- **No network unless declared** (Pablo, 2026-12-07): a session reaches only the hosts its job declares, on port 443, and only when nothing the job can read is a credential. Before a host is declared, `sandbox/confinement-drill.py --fronting HOST OTHER` checks that its tunnel cannot reach other services (PyPI's could, so no session reaches PyPI).
- **Rerun by declaration** (2026-12-07): every handled job says how a deployed fix is rerun, `kickstart`, `preflight` or `none` with a reason; a preflight pass alone does not confirm a fix.

Not built: a session cannot itself rerun the failing step with the job's credentials; the rerun happens only after the fix is deployed.

## Adding or changing a job

1. Decide where it runs (`hosting.md`, and the Mac reasons above).
2. Register it: a launchd job only through `~/repos/launchd/bin/launchd-install.py`.
3. Give it its alert route (`alerting.md`) and, if it must run on time, a second trigger (`scheduling.md`).
4. Confirm its watchdog covers it, or record the opt-out.
5. Retire a job with `launchd-retire.py`; remove its monitor in the alert service too.

## Instances

- Personal responder: meets 1 in part (confined sessions; network only to declared hosts; reruns only after a deployed fix), 2, 3 (a decision email; approval by command, no reply path), 4 and 5, and most of 6. Since 2026-12-07 it handles 48 of 51 jobs, 20 of them for diagnosis only: TangoDB's six, `ha-health-check` and the ph-ps sessions job through partial session copies (only the paths a session needs), gpg-agent and the SSH keychain loader from their plist, logs and state alone; the responder and the audit are covered by their own heartbeats (point 5); `com.PM2` carries a dated opt-out (its monitoring is off). When an audit pass fails four or more handled jobs, one diagnosis session looks for a common cause first and the jobs get one email; on `independent` each job gets its own session (2026-12-07). Not yet (TODO; `~/repos/launchd/plans/2026-12-05-responder-covers-every-job.md`): the live grouping drill (3c).
- ph-ps watchdog (audited from its code on 2026-12-05; gaps closed in ph-ps on 2026-12-07, `66ce69d65`..`4c1ebbba8` and `873e878dd`): meets all six. 2: a fix is Verified only when a successful run contains its commit (else Recovered, fix unproven). 3: needs-human arrives as one numbered decision list with recommendations; replies in Epoch's grammar (`1 do, 2 skip`, `N done`, `N: <instruction>`, `approve`) are recorded, and approved decisions start a session that carries out only those. 6: repeats attach to the open incident; another workflow's failure with the same error lines, or whose diagnosis names a cause (`CAUSE`) already open, points to that incident without a tag (a different-looking error still costs one diagnosis before it is grouped). 4: `scripts/check-automations` fails any workflow the watchdog does not cover unless `infra/watchdog/config.json`'s `opt_out` gives its reason, who decided and a review date, and an opt-out past that date fails (`873e878dd`; the one opt-out, `repo-checks-dispatch.yml`, is reviewed by 2027-06-07); cancelled runs alert unless a newer run of their concurrency group superseded them; the reconcile sweeps back to its last finished run. It does some things better than the reference, worth adopting elsewhere: per-workflow rules for which success covers a failure, coverage enforced before merge, a session that never holds a write token.
- Epoch's alert-responder: the reference.
- Personal GitHub workflows (The Hinge's daily issue, stafforini.com's filing watcher): alert only (TODO).
- To move to GitHub (TODO): the seven jobs marked A in the placement table.
