# Exposure watch

The yearly audit checks a fixed list against the current state and remembers
nothing, so it cannot see that something changed. `scripts/exposure-watch.py`
fills that gap: once a day it records what can reach what on this Mac,
compares it with the state Pablo last accepted, and holds each difference
that widens a reach until he accepts or reverses it. Its docstring defines
the facts, the comparison and the files; this reference says what an agent
does with it. Run every command from this skill's directory.

The daily run writes nothing in the folder that holds the profile, which is
a checkout other sessions commit from: what it finds stays in its own state
folder until a session reviews it. Only the commands of a review (`accept`,
`apply-narrowings`, `drop`, `set-state`) write the baseline files in
`exposure/` beside the profile, or a profile row.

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
| `listening-ports` (presence-based) | `machine.exposure-listening-ports` | a program listens on this machine only, or beyond it on a port | `listening-ports:lsof` |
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

`listening-ports` is presence-based: a listener is there only while its
program runs, and a program that is not running at the moment of a run has
not given up its access. So an accepted listener that a run does not see
stays accepted, and nothing is said when it is back. Only a listener nobody
has accepted is a widening, and one that is still undecided stays pending,
told once, however often its program stops and starts. The consequence: an
accepted listener stays accepted until a review removes it by hand, even
after its program is uninstalled ("Dropping an accepted fact" below). The
other three surfaces are not presence-based: there, an accepted fact a run
no longer sees is a narrowing, and its return a new widening.

Limits to keep in mind when judging a fact:

- Keychain facts come from each item's access list for decryption. The
  item's partition list, which also restricts which signed programs read it
  without a prompt, is not read. Items that share class, name and account are
  one object. Public keys and certificates are left out.
- Without administrator rights `lsof` shows only this user's programs.
- The watch samples once a day. What appears and disappears between two runs
  is never seen.

## Reviewing exposure changes

Use this when Pablo asks to review exposure changes, after a notice from the
watch, or when `status` shows pending widenings.

1. Run `python3 scripts/exposure-watch.py apply-narrowings`. The daily runs
   record each narrowing (a reach gone or narrowed, a protection back or
   stronger) in their own state and ask nobody; this moves them into the
   baseline files, marks the profile row of each accepted fact that is gone
   `n/a` with a note starting `gone`, and prints what it applied. It needs
   no decision. If it fails, a row could not be marked: fix the profile
   (`dashboard.py check-profile` says what is wrong) and run it again; what
   it could not apply stays recorded.
2. Run `python3 scripts/exposure-watch.py status`, then
   `python3 scripts/exposure-watch.py pending`. A last run that was not
   complete is dealt with first: its `failures` say which source could not be
   read, and an unread source hides whatever changed in it.
3. For each pending widening, find what made it. The change was made between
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
4. Present one numbered list, one item per widening: what can now reach what
   in plain words, whether it is wide, what made it (commit, session or
   unknown), and a recommendation, accept or reverse, with its reason.
   Recommend reversing a wide one unless a named workflow needs exactly that
   width and no narrower grant would serve it; when a narrower grant would,
   say which. Recommend accepting what a declared, intended change made.
5. Carry out each decision.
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
6. Reconcile declared exposures. Read the `Exposure:` lines of the commits
   since the last review (`git log --since=DATE --grep='^Exposure:'`); for each
   that is not `Exposure: none`, find its profile row or its baseline fact.
   List any declared exposure that has neither: either the watch has no
   surface for it, which is a gap to report, or the change was undone.
7. Commit what the review changed in the profile's repository: the profile
   and the `exposure/` folder beside it, and nothing else. Other sessions
   work in that checkout, so use `commit-own commit -m MSG PROFILE
   EXPOSURE-FOLDER`, which commits only the paths named; never `git add -A`
   or `git commit -a` there.
8. Finish with `python3 scripts/dashboard.py check-profile`, which must
   pass. If it does not, fix what it names and commit again.

A fact that went away and came back between two reviews shows twice: step 1
applies its narrowing, and the list of step 4 has it as a new widening.
Accepting it there restores it.

### Dropping an accepted fact

On a presence-based surface nothing a run sees ever removes an accepted
fact, so a review does. `python3 scripts/exposure-watch.py accepted --surface
listening-ports --not-seen` lists the accepted listeners the current reading
lacks. One reading says only that the program is not running now: before
proposing to drop one, check that the program is gone or no longer meant to
listen, and put the drops in the numbered list of step 4. Then
`python3 scripts/exposure-watch.py drop --surface listening-ports FACT-ID...
--note "why"` removes the facts named from the baseline and marks their rows
`n/a` with a note starting `dropped`. A dropped listener that is seen again
is a new widening. `drop` works on any surface, for a reach fact that should
no longer count as accepted; a protection is never dropped.

## Activating a surface

Each surface is turned on by itself, through its own baseline review and its
own silent week. Several surfaces may be in their silent week at once.

1. Write its first output to a private scratch file (mode 0600, outside any
   repository and outside Drive): `python3 scripts/exposure-watch.py collect
   --surface S`. Review it with Pablo: every wide fact one by one, the rest
   by group. Reverse first what he does not want standing, and collect again.
2. Accept exactly what was reviewed:
   `python3 scripts/exposure-watch.py accept --surface S --first-output
   --from FILE`. Delete the scratch file.
3. `python3 scripts/exposure-watch.py set-state S silent`. The daily run now
   compares the surface and records what it finds, and sends nothing. Commit
   the `exposure/` folder and the profile as in step 7 of the review.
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
  session. It compares by the same rules, records narrowings as a run does
  and sends nothing. Then review as above, from step 1.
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
  no model, and gets no Full Disk Access. It reads the baseline files and
  writes only its own state folder. How it is scheduled and monitored is
  machine-specific and lives with the machine's other jobs.
