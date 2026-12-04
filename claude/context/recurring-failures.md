# Recurring failures: open causes block what depends on them

Principle (Pablo, 2026-12-04): when a failure has happened before, its root
cause is open until measured data shows it gone. While it is open, the
actions that would only be safe with it fixed are blocked by code, not by
prose.

Each such failure has three parts, in its governing note or project doc:

1. **An open-cause entry** at the top of the note, in a table: the cause,
   what it blocks, what enforces the block, and "Fixed when", the measured
   data that would close it (a count over a stated period, read from a
   monitor's state file). A quiet period, one success, or an agent's
   impression never closes a cause. A status line that says "no X since ..."
   or "fixed" must cite that data.
2. **A monitor** that measures the failure's signature continuously and
   keeps the "Fixed when" verdict in a state file. It alerts through the
   shared alert service (`alerting.md`). Without a monitor, the cause stays
   open, however long things look quiet.
3. **A guard** in the shared agent guard (`lib/python/agent_guard/policies/`,
   both runtimes) that denies the blocked actions while the monitor's
   verdict is not "fixed", fails closed when the state file is missing or
   stale, and has an override only for one command Pablo approved in chat
   after seeing the verdict.

Before proposing a fix or an action in an area with a governing note, read
its open-cause table. Before calling anything fixed, cite the monitor.

## Why

Time Machine, 2026 (private note
`~/repos/notes/mac-hardening/time-machine.md`): a note recorded a cause as
gone from a quiet stretch, and an agent trusted that line and acted on it.
Sessions before had each fixed the visible symptom.

## Instances

| Failure                                          | Note                                  | Monitor                                                            | Guard                                                                                                               |
|--------------------------------------------------|---------------------------------------|--------------------------------------------------------------------|---------------------------------------------------------------------------------------------------------------------|
| Time Machine SMB stalls                          | `time-machine.md` (pointer)           | `com.stafforini.mac-backup-health`, `smb-stalls.json`              | `time_machine`                                                                                                      |
| day-tracker watchdog kills from machine overload | launchd repo `logs/2026-12-0[2-4].md` | day-tracker `watchdog-kills.jsonl` (disk columns fixed 2026-12-04) | TODO: the open cause (agent fan-out; TangoDB's machine-wide limit, 2026-12-04) has no open-cause entry or guard yet |
