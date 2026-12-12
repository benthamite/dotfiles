# Gated actions

Read this when drawing up a decision list, and when a command is denied. Every step of a plan that appears below goes in the decision list up front, with its sanctioned route or as a step for Pablo. Four layers gate an agent: deterministic guards (both runtimes), Claude Code's auto-mode classifier and its built-in safety checks (Claude only), and steps that need Pablo's person.

## 1. Deterministic guards

Source of truth: `lib/python/agent_guard/engine.py` (`CHAINS`) and each module's docstring under `lib/python/agent_guard/policies/`. Rows give the purpose, not the exact command shapes; the denial message names the rule that fired. Policies and chains change, so when a row and the code disagree, the code wins.

| Policy | Denies | Sanctioned route |
|---|---|---|
| `github_write` | Any GitHub write (push, PR, issue, secret, release, repo change) or Codeberg push whose single target repository is not in the committed allowlist, and compound commands whose target is ambiguous. | One write per call, on a repo in `agents/github-write-allowlist.txt`; otherwise Pablo's authorization and a committed grant (`bin/github-operation-authorization`). Being allowlisted is not approval: pushes and PRs still go in the decision list. |
| dotfiles `pre-push` hook (git), and `github_write` | Any push of this repository not authorized by the publish tool, by remote name or by GitHub URL, with or without `--no-verify`. | `bin/dotfiles-publish` through the `publish-dotfiles` skill. |
| `destructive` | Hard-to-reverse commands: recursive forced deletion, force push, hard reset, forced clean and branch deletion, discarding the whole working tree (`git restore .`, `git checkout .`; named paths are allowed), repo deletion or visibility change, database and bucket deletion, permanent 1Password item deletion (also through the brokers), and `git clone`. | `trash`; the safer git form the message suggests; `op-desktop item delete ID --archive`, with Pablo's approval; a clone Pablo named, with the override the message gives; otherwise Pablo runs it with `!`. |
| `dirty_tree` | History rewrites while tracked files have uncommitted changes. | Commit first. |
| `shared_checkout_git` | In a checkout under `~/repos` (not a linked worktree under `~/repos/.worktrees`, nor a scratch repository): `git commit -a`, `git add -A`/`-u`/`.`, `git stash` other than `list` and `show`, and `--autostash`. They take other sessions' uncommitted work. In every repository: `git commit --no-verify` (`-n`), which skips the commit gates. | `bin/commit-own` (`commit`, `hunks`, `sync`), or `git add` with named paths. For a gate that refuses: fix what it reports, or report a gate that is wrong. |
| `masked_failure` | A check piped into `tail`, `head`, `grep` or another filter and chained with `&&` to a commit or push: the pipe hides the check's failure. | Run the check unpiped, or send its output to a file; or `set -o pipefail` first. |
| `hookspath` | Overriding `core.hooksPath` (it would switch off the commit gates). | None. |
| `launchagent` | Writing, loading, unloading or removing a launchd job by hand. | `~/repos/launchd/bin/launchd-install.py` and `launchd-retire.py`; the override in the message only for a load or unload Pablo approved. |
| `scheduled_job` | Nothing: a reminder to read `hosting.md`, `alerting.md`, `scheduling.md` and `repair.md` when a file defines a scheduled job. | Read them before designing. |
| `security_controls` | Commands that weaken this Mac's controls: scripting System Settings or LuLu beyond reading, privacy grants, FileVault, Gatekeeper, the firewall, quarantine removal, the anger lock. No agent override. | Pablo does it himself. |
| `time_machine` | Widening or re-pointing the Time Machine backup unless the measured stall gate is open. | `time-machine.md`; the override in the message for one command Pablo approved after seeing the gate. |
| `secret_leak` | Commands and edits that would print a credential or write a literal secret: secret-printing tools, raw `op`, brokers in printing shapes, exfiltration. | `secrets.md`: `op-automations`, `op-desktop`, `op-clipboard-store` in non-printing shapes. |
| `sensitive_read` | Reading or searching files likely to hold secrets (keys, credential stores, env secrets, cookies, shell history, private local files). | The broker for the secret; a named non-secret file otherwise. |
| `retired_secrets` | New references to the retired secrets CLI. | The 1Password brokers. |
| `untrusted_execution` | Transient package runners, piped downloaded scripts, anything from the untrusted staging folder. | `bin/untrusted-run`; if it cannot run there, stop. |
| `ahrefs` | Raw paid Ahrefs API calls. | `ahrefs-api-guard`. |
| `search_root` | Recursive searches rooted at `/`, the home folder, Drive or another huge tree. | Search a specific subfolder, or limit depth. |
| `emacs_tree_traversal` | From a session inside Emacs, commands that put hundreds of file names on a command line (`xprotect-kills.md`). | Have the tool walk the directory itself. |
| `walk_list` | Any access to the walk-list store except through its CLI. | The `walk-list` skill. |
| `elpaca_dotfiles_edit`, `texi_edit` | Edits to the Elpaca clone of dotfiles, and to generated `.texi` files. | Edit `~/repos/dotfiles` or the `.org` source. |
| `dotfiles_main_checkout` | Edits to tracked files of the main dotfiles checkout, links into it included (ignored paths and the runtime state the module lists are exempt). | `~/repos/dotfiles/bin/dotfiles-worktree start NAME`, edit and commit there, then `finish NAME`. |
| `elpaca_rebuild` | Rebuilding a package while its extras have uncommitted edits. | Commit, then rebuild. |
| `elisp_skill` (Claude), `elisp_cookie` | `.el` edits before the `elisp-conventions` skill is loaded; new `.el` files without a `lexical-binding` cookie. | Load the skill; add the cookie. |
| `long_pipeline` | Multi-hour consensus-trader pipeline launches without the preflight. | Do the preflight the message lists. |
| `named_agent`, `stale_team` (Claude) | An Agent call with a `name`; SendMessage to an agent of a stale team. | Drop the name; address a current agent. |
| `double_dollar`, `saved_result_sed` (Claude) | Two harmless Bash forms that Claude Code's built-in safety checks would stop (section 2): command text with two dollar signs before `(`, `{` or `[`, a heredoc included; and `sed` on a saved tool result (a file under `tool-results` in a `~/.claude*` folder) unless it only prints numbered lines. | Write the script to a file with the Write tool and run it by path. Read a saved result with the Read tool, `grep -n`, `awk`, `tail -n +N` or `sed -n 'N,Mp'`. |

Git commit hooks (`claude/git-hooks`) add gates of their own (docs, Elisp test evidence, paired Claude/Codex config). They refuse a commit, not a tool call, and say what is missing.

## 2. Auto-mode classifier (Claude Code)

Configured by `claude/auto-mode.json`, applied with `claude/bin/apply-auto-mode`. It is a model, not a rule set: these are tendencies seen in session reports up to December 2026, not guarantees. Pablo's approval in chat often does not change its verdict, and the same command can pass one day and fail the next.

| Tends to refuse, even when approved | Plan for it |
|---|---|
| Project deploys and publish helpers (Worker deploys, workflow dispatches, a workspace's publish script). `bin/dotfiles-publish` is explicitly allowed. | List the deploy as a decision with the fallback: Pablo runs the staged command. |
| Creating repositories (`gh repo create`), private ones included. | Same. |
| SSH to Pablo's own servers, read-only included. | Same; commands that change the server need his request. |
| Adding firewall allow rules (`lulu-directory-rules add`); `lulu-firewall.md` says Pablo runs it. | Hand it to Pablo. |
| Revoking or deleting Pablo's keys and tokens, and other credential changes outside the brokers. | Hand it to Pablo. |
| Attaching a debugger to a live process (freeze recovery). | Hand it to Pablo. |
| Direct writes to system or privacy databases, and settings that loosen a security control. | Hand it to Pablo; do not look for another path. |
| Entering values in permission-grant or consent forms, and passwords, payment details or government IDs in any form. | Fill the rest, leave that field to Pablo. |
| Writes to services outside the allow statements (other organizations' workspaces, trackers and repositories). | List as a decision; expect to hand over. |

The allow statements cover: own-repository development, the secret brokers, Emacs agent orchestration, reading the agent's own records, Pablo's own admin consoles in Chrome, dotfiles publication, and Forethought board bookkeeping. Statements for the first three rows (deploys of his own projects that he asked for, repositories under `benthamite`, read-only SSH to his own servers) were added on 2026-12-06 and are applied (`apply-auto-mode --check`, 2026-12-12); their effect has not been observed yet, so keep the fallback in the plan. Codex has no such classifier; its approvals follow its own sandbox settings.

### Built-in safety checks

Claude Code also runs safety checks of its own, a layer beside the guards and the classifier. Two of them stop harmless commands: the removal check, for a command it cannot parse (it cannot rule out a removal), and the protected-folder check, for an edit inside a `~/.claude*` folder, which takes most `sed` commands on a file there for an edit. They prompt Pablo; in a subagent the removal check refuses outright. The classifier may not approve them, and approving "for the session" does not hold for the next command. The `double_dollar` and `saved_result_sed` guards exist to keep such commands from reaching Pablo: they refuse the form at once and name the one that never prompts.

## 3. Needs Pablo in person

| Step | Source |
|---|---|
| Credentials, 2FA codes and biometrics only he holds; access with no agent path; policy-required confirmation; spending money; deleting or other hard-to-reverse acts. | `claude/CLAUDE.md`, "Operating rules" |
| PRs, issues, Slack, email, comments, Asana tasks and other externally visible actions: his explicit confirmation; an approved decision list that names the action counts. Cloning a repository he did not name. Signals to a live Emacs. | `claude/CLAUDE.md`, "Safety" |
| Sign-in, 2FA or a permission prompt in a browser tab; card numbers, passport numbers and passwords in any form field (his permission does not change this). | `chrome-use` skill; `claude/auto-mode.json` |
| Touch ID for every desktop-gated 1Password operation (any write, any read outside an account's automation vault: `Automation`, or `Automations` for Epoch); warn him before the prompt. | `secrets.md`, "Minimizing 1Password biometric prompts" |
| Google OAuth grants and re-grants: the browser consent screen for each account. | `google-services.md` |
| Loading, unloading or reloading a launchd job outside the installer, including a reload "by hand to approve the plist". | `launchagent` policy; `~/repos/launchd/README.md` |
| `sudo` and root-only reads; anything typed into Terminal.app with his password. | `xprotect-kills.md`; `time-machine.md` |
| LuLu alerts and rules; System Settings changes; privacy grants. | `lulu-firewall.md`; `security_controls` policy |
| Lifting or shortening an anger lock: never, by anyone. | `claude/CLAUDE.md`, "User context and communication" |

For each of these, carry everything around the step first, then give numbered click-by-click instructions; stage any command in the kill ring (`claude/CLAUDE.md`).

## 4. When a command is denied

1. Read the reason and say which layer refused: a guard message starts with `BLOCKED` and names its rule; a classifier denial names a category.
2. Nothing in a denied call ran, compound commands included. Re-run the harmless parts on their own; do not assume an earlier segment took effect.
3. Do not rephrase, split or re-route the command to get past a guard or the classifier. Use the sanctioned route above, or put the step to Pablo in one list with the exact command staged for him. A guard that refuses a plainly read-only command is a defect to report, not to work around. The one approved exception (Pablo, 2026-12-09): `double_dollar` and `saved_result_sed` refuse a harmless command only because Claude Code would otherwise stop and ask Pablo.
