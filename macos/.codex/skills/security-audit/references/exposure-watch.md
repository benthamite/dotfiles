# Exposure watch

The yearly audit checks a fixed list against the current state and remembers
nothing, so it cannot see that something changed. `scripts/exposure-watch.py`
fills that gap: once a day it records what can reach what on this Mac,
compares it with the state Pablo last accepted, and holds each difference
that widens a reach until he accepts or reverses it. Its docstring defines
the facts, the comparison and the files; this reference says what an agent
does with it. Run every command from this skill's directory.

A fact is a name and a setting, never a secret value. The baseline, the
pending widenings and the profile rows still name Keychain items, accounts
and programs: they are private. Nothing from them goes in this skill, in a
public repository or in a report meant for others. `status` and
`collect --counts` name no fact; use them when names are not needed.

## Surfaces

| Surface | Catalog ID | A fact says | Sources |
|---|---|---|---|
| `keychain` | `machine.exposure-keychain` | a login-Keychain item admits an application, or all applications | `keychain:login` |
| `privacy-grants` | `machine.exposure-privacy-grants` | a program holds a privacy grant | `privacy-grants:system`, `privacy-grants:user` |
| `listening-ports` | `machine.exposure-listening-ports` | a program listens on this machine only, or beyond it on a port | `listening-ports:lsof` |
| `system-protections` | `machine.exposure-system-protections` | a sharing service is on; a protection (FileVault, Gatekeeper, System Integrity Protection, the application firewall, LuLu's filter) is in force | one per service or protection |

A widening is marked wide when the reach is held by a general-purpose program
(a shell, an interpreter, `osascript`, the Keychain tool: whatever script it
runs holds the reach), is open to all applications, or goes beyond this
machine.

Each source is `read`, `expected-unread` or `failed`. Unread is never empty:
the accepted facts of an unread source stay, and it produces no difference.
Expected unread today: `privacy-grants:user` always from macOS 27 on, and
`privacy-grants:system` in any process without Full Disk Access, which the
daily job never has. Those are read as "The monthly read" says. Any other
unread source is a failure: the run exits 1 and sends no heartbeat.

Limits to keep in mind when judging a fact:

- Keychain facts come from each item's access list for decryption. The
  item's partition list, which also restricts which signed programs read it
  without a prompt, is not read. Items that share class, name and account are
  one object. Public keys and certificates are left out.
- Without administrator rights `lsof` shows only this user's programs. A
  program that is not running at the time of a run has no listener, so its
  accepted fact is recorded as gone and its return is a new widening.
- The watch samples once a day. What appears and disappears between two runs
  is never seen.

## Reviewing exposure changes

Use this when Pablo asks to review exposure changes, after a notice from the
watch, or when `status` shows pending widenings.

1. Run `python3 scripts/exposure-watch.py status`, then
   `python3 scripts/exposure-watch.py pending`. A last run that was not
   complete is dealt with first: its `failures` say which source could not be
   read, and an unread source hides whatever changed in it.
2. For each pending widening, find what made it. The change was made between
   the run before its `first_seen` date and that date.
   - Commits: in the repositories that configure this Mac, read the commits
     of those days and their `Exposure:` lines
     (`git log --since=DATE --until=DATE --format='%h %s%n%b'`). A line
     `Exposure: <what can now reach what>` that matches the fact is its
     declared cause.
   - Sessions: when no commit explains it, use `find-past-session` with the
     item's or program's name and the date.
   - Neither: say that nothing explains it. An unexplained widening is not
     accepted on a guess; route an unknown program to `audit-mac-app`.
3. Present one numbered list, one item per widening: what can now reach what
   in plain words, whether it is wide, what made it (commit, session or
   unknown), and a recommendation, accept or reverse, with its reason.
   Recommend reversing a wide one unless a named workflow needs exactly that
   width and no narrower grant would serve it; when a narrower grant would,
   say which. Recommend accepting what a declared, intended change made.
4. Carry out each decision.
   - Accept: `python3 scripts/exposure-watch.py accept ID... --note "what made
     it and why it stands"`. This moves the fact into the baseline and writes
     its profile row, `CATALOG-ID:instance`, through the dashboard's own `set`
     command. Never edit a baseline file or such a row by hand.
   - Reverse: make the change yourself where the guard policy lets you (stop
     a listener a session started, remove a setting from a tracked file).
     Otherwise give Pablo click-by-click steps: Keychain Access, the item,
     Access Control; System Settings > Privacy & Security, the category;
     System Settings > General > Sharing. Then
     `python3 scripts/exposure-watch.py close ID... --note "how it was
     reversed"`, which reads the surface again and refuses while the widening
     still stands.
   - Undecided: leave it pending. The watch lists it again once a week.
5. Reconcile declared exposures. Read the `Exposure:` lines of the commits
   since the last review (`git log --since=DATE --grep='^Exposure:'`); for each
   that is not `Exposure: none`, find its profile row or its baseline fact.
   List any declared exposure that has neither: either the watch has no
   surface for it, which is a gap to report, or the change was undone.
6. Finish with `python3 scripts/dashboard.py check-profile`, which must pass,
   and commit the profile and the `exposure/` folder beside it.

Narrowings need no decision: the run that sees one updates the baseline,
marks the matching accepted row `n/a` with a note starting `gone`, and keeps
a line in the history file.

## Activating a surface

Each surface is turned on by itself, after its predecessor has passed.

1. Write its first output to a private scratch file (mode 0600, outside any
   repository and outside Drive): `python3 scripts/exposure-watch.py collect
   --surface S`. Review it with Pablo: every wide fact one by one, the rest
   by group. Reverse first what he does not want standing, and collect again.
2. Accept exactly what was reviewed:
   `python3 scripts/exposure-watch.py accept --surface S --first-output
   --from FILE`. Delete the scratch file.
3. `python3 scripts/exposure-watch.py set-state S silent`. The daily run now
   compares the surface and records what it finds, and sends nothing.
4. After seven days on which the surface was actually read (`status` counts
   them, and the differences seen), go through those differences with Pablo
   (`pending --all`). Turn notices on with `set-state S active` only if at
   most two of them were not real changes. Otherwise the collector is too
   noisy: report which facts churned, and leave the surface silent until
   that is fixed.

A source that becomes readable only later (a session with Full Disk Access
reads `privacy-grants:system` for the first time) shows in `status` under
`awaiting_first_baseline`. Its facts are compared only after step 2 has been
done for it.

## The monthly read

A repeating monthly task covers what the daily run cannot read, so that no
surface is left with no reader. `status` lists them under `expected_unread`.

- A source a session can read and the job cannot (`privacy-grants:system`,
  from a session whose host application has Full Disk Access): run
  `python3 scripts/exposure-watch.py compare --surface privacy-grants` in that
  session. It compares by the same rules and sends nothing. Then review what
  is pending, as above.
- A source no process can read (`privacy-grants:user` from macOS 27 on): read
  it with Pablo in System Settings > Privacy & Security, category by
  category. Write what is there to a private scratch file in the format
  `collect` prints for one surface, with the source marked `read`:
  `{"surface": "privacy-grants", "sources": [{"id": "privacy-grants:user",
  "status": "read"}], "facts": [...]}`. Each fact is
  `{"id": "privacy-grants:SERVICE:CLIENT", "polarity": "reach", "object": the
  same as the id, "width": "general" for a program that runs scripts and
  "narrow" otherwise, "source": "privacy-grants:user", "text": "CLIENT holds
  SERVICE"}`, with the client written as in the accepted facts of the system
  database. Then `python3 scripts/exposure-watch.py compare --surface
  privacy-grants --from FILE` (the first time, `accept --surface
  privacy-grants --first-output --from FILE`), review what is pending, and
  delete the file.

## Setting up

- The profile needs one row per catalog ID above before `check-profile`
  passes: `python3 scripts/dashboard.py set CATALOG-ID --state unknown --basis
  seen --item "TITLE"` for each that is missing.
- `run` sends its notice and heartbeat through the alert client named by
  `exposure_watch.alert_client` in the skill's configuration (with
  `exposure_watch.monitor` for the monitor's name, `exposure-watch` by
  default), or by `--alert-client`. Without one, `run` compares and records
  and exits 1.
- The daily job runs `python3 scripts/exposure-watch.py run`, plain code with
  no model, and gets no Full Disk Access. How it is scheduled and monitored
  is machine-specific and lives with the machine's other jobs.
