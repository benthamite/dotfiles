# Personal update lanes

The scan job records pending Homebrew updates. The delayed job waits seven days
for each release and checks its version and artifact checksum again inside
Homebrew before installation. Formula revisions, bottle rebuilds, and changed
artifact checksums start a new waiting period, even if a displayed version has
not changed. Existing state without artifact observations starts a fresh period
on its next scan; old version-only timestamps do not authorize installation.

Homebrew installs only a formula's newest release, so waiting for the newest
release to age never upgraded a formula released more often than every seven
days (awscli, almost daily), nor anything that needed it. When a homebrew/core
formula's newest release has not aged, the delayed and fast lanes install its
newest release published at least seven days ago instead. homebrew-core's
history keeps every earlier recipe, and the commit "NAME: update VERSION
bottle." publishes its bottles, which stay downloadable; that commit's time is
the release's age (Pablo, 28 Nov 2026). The same applies to dependencies: a
dependency whose newest release has not aged goes as an earlier release when it
satisfies the minimum version the dependent's bottle records (Homebrew's own
test of whether a dependency must be upgraded). Earlier releases install first,
dependencies before dependents, each through the same guard, so a dependent
installed afterwards does not pull a newer one. The next aged release follows on
a later run. Casks work the same way from homebrew-cask's history: the cask as
it stood seven days ago is its newest release that has aged, installed through
the cask guard when its checksum is recorded, its download is still served (the
vendor, not Homebrew, hosts it) and, for a cask that updates itself, the
installed application is older than it, so an earlier release never replaces a
newer self-updated app. A cask upgrade quits the running application, as any
Homebrew cask upgrade does. Formulae from other taps still wait for their newest
release. Each earlier release installs in its own guarded Homebrew run and is
logged as it finishes, `installed earlier release KIND/NAME VERSION` or `failed
to install earlier release KIND/NAME VERSION: reason`. One failure does not stop
the others or the normal upgrades that follow; the run then ends with an error
naming every failure (29 Nov 2026: Homebrew declined brave-browser, the first
cask planned, and the casks after it and every normal upgrade were skipped).

Discovery includes self-updating casks and reads their installed application
bundle versions. Homebrew receipts can lag an application's own updater, and
Homebrew's normal bundle comparison can miss Brave's Chromium-prefixed version
format. The scan compares numeric release and build versions, normalizes that
Brave-specific prefix, and omits bundles already at or ahead of the cask release.
Homebrew reports bundle versions only for casks that install an app, so
self-updating casks installed by a pkg or script (Karabiner-Elements, macFUSE,
Mullvad VPN, Google Drive, gcloud-cli, Tailscale) have their install location
listed in `INSTALLED_VERSION_SOURCES` in `bin/personal-updates`.
It checks installed bundles even when their receipts claim the current release.
An older bundle with a current receipt is reported as needing a verified
reinstall, because Homebrew's upgrade command would otherwise skip it.
Missing or incomparable bundle versions appear with an explicit check error and
are deferred by the delayed lane; an old receipt is not permission to overwrite
an unverified self-updated application. These checks do not shorten the waiting
period or exempt checksum-free artifacts.

Homebrew makes its own comparison of a self-updating application's bundle
version before it upgrades a named cask, and it can disagree with the scan's.
From 25 Nov 2026 it applies that comparison to `--greedy` upgrades too, and it
reads Brave's bundle 157.1.99.57 (release 1.99.57) as newer than cask
1.100.58.0. It then declines with only a warning ("Not upgrading brave-browser,
no newer app version was detected"): the earlier-release install failed the job
on 29 Nov 2026, and `brew upgrade` exits 0, so the normal lane would have logged
an upgrade that never happened. Both lanes therefore ask Homebrew first. The
helper records, for each installed cask and for each planned earlier cask
release, whether Homebrew considers the installation outdated against that exact
release (`homebrew_outdated`). A cask Homebrew would decline is deferred with
`Homebrew does not consider the installed application (VERSION) older than
RELEASE and would not install it`, reported on every run because waiting does
not resolve it; it clears when the application updates itself or Homebrew's
comparison changes. Homebrew's verdict is never overridden with a forced
install. A refusal the plan did not predict still fails the job: the helper
aborts when Homebrew returns without upgrading a cask it was asked to, in the
earlier-release install and after `brew upgrade --cask`.

The delayed lane also checks implicit dependencies. Each scan records, per
package, the dependencies Homebrew would install or upgrade with it, the way
Homebrew's installer decides: a runtime formula dependency anywhere in the
expanded tree is upgraded only when its installed version is older than the
one recorded in the tab of the package's bottle (Homebrew skips a satisfied
dependency but still expands the dependencies beneath it). When the bottle's
tab cannot be read, every outdated dependency counts. For casks, the set is
formulae with no linked installation and casks not installed. A candidate whose
transitive recorded dependencies are not all age-qualified is deferred with a
message naming them, so the job exits cleanly while they age. Counting every
outdated dependency instead, as the lane did until 28 Nov 2026, starved
packages with large trees: one of their dependencies almost always had a
release younger than seven days (gtk+3 waited 33 days). The in-Homebrew
guard remains the authoritative check for a dependency that has not completed
its waiting period, and it blocks the installation. Holds and excluded casks
apply to these dependencies too. Metadata changes after candidate selection are
checked against the actual installer object, before a formula install or the
removal of a predecessor cask. Automatic Homebrew refresh and unrelated dependent
upgrades are disabled for the guarded operation.

Because Homebrew does not upgrade dependents here, a candidate is also deferred
when its upgrade, or that of anything upgraded with it, would remove a library
that an installed formula not upgraded in the same run still links
(2026-11-09: simdjson went ahead while node's rebuild waited on other
dependencies, its new bottle lacked the library node linked, and node no longer
started). The lane reads which libraries each installed formula links from
`brew linkage --cached` and lists the new bottle's files after downloading it
into Homebrew's cache (checksum-verified, not installed; a dry run downloads
too). The two then go ahead together once the dependent's release has aged. A
bottle that cannot be listed defers the candidate. Until 28 Nov 2026 the lane
deferred a candidate while any waiting package depended on it at all, which
let one package released more often than every seven days (awscli) hold lz4,
zstd and ca-certificates, and every package that pulls them in, for weeks.
For an earlier release, the files of its own bottle are listed. Each `delayed` run also runs `brew linkage` and
alerts on any installed formula with missing libraries ("Broken dependencies"
or "Missing libraries"), however it broke. It reads the plain report, not
`--test`, whose exit status also covers packaging findings that break nothing
(2026-11-24: Homebrew began failing `--test` on undeclared dependencies).
If an approved cask upgrade fails, Homebrew may restore that exact recorded
predecessor. This exception exists only during its rollback; it cannot authorize
an unrelated older cask or a fresh installation of the predecessor.

The guard supports checksum-identified casks and bottled formulae. It refuses
`latest`/checksum-free artifacts, source builds, and a bottle's fallback to a
source build. A formula whose stable source is a pinned VCS checkout (a git tag
or svn revision) has no source checksum; it is identified by the checksum of
the bottle Homebrew would pour on this host, and it stays unchecked when no
bottle applies. Homebrew's separate build process can reload a changed recipe
after the parent installer check. Refusals are explicit errors or
deferral messages; the updater never retries with an unguarded upgrade. The Ruby
adapter uses Homebrew's installer classes and needs compatibility verification
when those interfaces change. It runs inside Homebrew as the command `brew
personal-updates-helper` (`personal-updates-helper.rb` here), which
`personal-updates install-helper` links into the local tap benthamite/local and
trusts by name; the job stops with that instruction when the link is missing.
It used to run through `brew ruby`, which re-executes Ruby after Homebrew has
deleted `HOMEBREW_MACOS_ARM_DEFAULT_PREFIX` from the environment, so recipes
that leave the cellar implicit, common in earlier recipes, looked unbottled.

The age check identifies package binaries and source-download metadata, not
Homebrew recipe code. It still trusts Homebrew, tap recipes, cask installer
actions, and formula post-install code. It is not a sandbox for malicious
Homebrew recipes or a guarantee that their code has aged seven days.

`delayed --dry-run` reports `eligible`, `earlier`, `deferred` and
`security_fixes` entries without updating the saved state. It checks current metadata; it does not install
anything, though the library check downloads bottles into Homebrew's cache. A newly
observed release or dependency completes its waiting period through subsequent
scans, so retrying does not grant immediate approval.

Scans observe declared runtime dependencies without downloading cask archives.
An additional unpacking helper discovered only during a download is refused if
it would need installation and has no age-qualified observation. The guard does
not silently exempt those helpers.

## Security fixes

The seven days protect against a malicious or broken release, but they also
delay a release that fixes a known vulnerability. So a formula's newest release
waits one day instead of seven when it fixes a published advisory that affects
the installed version, and no time at all when CISA's catalogue of known
exploited vulnerabilities lists the advisory (Pablo, 28 Nov 2026). Everything
the release brings with it still waits the full seven days. Each such install
sends a notice ("Notice: personal-updates", news rather than a failure; by
email) through the shared alert service and logs `installed NAME VERSION after
1 day instead of 7` or `without waiting`, naming the advisories. Casks are not
covered: the advisories below are filed against source repositories, which most
cask applications do not publish, and browsers update themselves anyway.

The advisories come from OSV's GIT ecosystem, which files advisories against
upstream source repositories with the affected release tags enumerated. The
delayed job downloads the whole ecosystem weekly (`all.zip`, about 225 MB, into
`~/.cache/personal-updates/osv`), and on other days only the records OSV lists
as changed since. It also downloads CISA's catalogue each run. All matching is
local, so the list of installed software never leaves this Mac. An advisory
counts when it has a fix, covers the installed version (by tag or version
range) and does not cover the new one. Release tags are compared from their
first digit with `_` read as `.` (`curl-8_3_0` is 8.3.0, `n9.0.2` is 9.0.2).

A formula maps to repositories through its stable, head and homepage URLs, its
`download.gnome.org` project, any repository named NAME/NAME (`sqlite/sqlite`)
and the entries in `advisory-repositories.txt` (python@ versions are
`python/cpython`). On 28 Nov 2026 this found advisories for 173 of 401 installed
formulae, including curl, openssl, node, git, python, sqlite, libxml2, glib,
ffmpeg and imagemagick. OSV has none for giflib, gettext or nghttp3, so their
fixes still wait seven days.

A missing tag is the evidence that a release is unaffected, so the check is only
as current as the record: a record built before the new release was tagged does
not list it either way, and then a release that lacks the fix would still count
as fixing it. When the download fails, the job alerts and uses the data from
the last successful download, naming its date; with no data at all every update
waits the full period.

## Tap lag

`brew outdated` compares an install only with what its tap advertises, so a
third-party tap that stops following its upstream looks current forever
(wuzapi's tap stayed at 1.0.5 for a year while upstream released v1.1.1).
After each `scan`, `personal-updates tap-lag` compares every installed formula
and cask from a tap other than `homebrew/core` and `homebrew/cask` with its
GitHub upstream: the repository of the first github.com URL among its stable
URL, head URL and homepage; its latest release, or, when it has none, its
highest version-like tag (all pages, or the check fails). A newer upstream is
alerted through the `personal-updates` monitor with both versions and the
release date ("date unavailable" for a tag). It is detection only: nothing the
other lanes install changes.

A package with no GitHub source, no release or version-like tag, or versions
that do not compare is alerted as "cannot check", so none goes unchecked
silently; exempt it with a reason in `tap-lag-exempt.txt` (a tap or a
`tap/name`). A failed GitHub request is only logged, unless the same package
has failed three scans in a row. Streaks and last results live in
`~/.local/state/personal-updates/tap-lag.json`. `tap-lag --dry-run` prints the
findings without saving or alerting. Requests use `/usr/bin/curl` without a
token, about one per package a day.

`brew livecheck` is not used: it is a developer command whose first run
installs Homebrew's developer gems from rubygems.org, unaged, and for these
taps it would read the same GitHub data.

## Codex model

Codex has no setting that follows its most capable model: `model` in each
home's `config.toml` names one version, and with no `model` Codex picks its
everyday model. Each `scan` therefore runs `personal-updates codex-model`,
which compares the model pinned in `~/.codex` and every `~/.codex-*` home with
the one listed model whose description in that account's catalog says "most
capable" (the catalog has no field for capability). A home pinned to another
model is switched to it: the scan rewrites that one line of the home's
`config.toml`, logs `codex model switched`, and sends Pablo nothing (Pablo,
2026-12-12: he wants the best model and no message about it; until then the
scan emailed him to change the pins by hand). The default home's file is
`codex/config.toml` in the main dotfiles checkout, where a switch stays
uncommitted in the working file, next to the entries Codex itself writes
there; `dotfiles-worktree finish` refuses a commit that touches that file.

The catalog is read live: `codex debug models` refreshes
`models_cache.json`, and a cache older than a day is not trusted, because that
command prints Codex's built-in list without any error when a home is signed
out. A home whose own catalog cannot be read is compared with the best model
the other homes report.

The scan cannot tell which model is best when no home can be read, or when no
model or more than one carries the phrase. The catalog depends on the Codex
version: an outdated Codex is not offered the newest model, yet its list
already calls the previous one "previous generation" (2026-12-12: the 02:15
scan ran Codex 0.177.0, the 03:00 fast lane then installed 0.177.3, and Pablo
got an email that asked nothing of him). So while Homebrew offers a newer
Codex the scan logs the state and waits. Otherwise it counts, and on the third
scan in a row it fails, which hands the incident to the launchd responder, not
to Pablo. State lives in `~/.local/state/personal-updates/codex-model.json`.
`codex-model --dry-run` prints what it would switch without saving or changing
anything.

Claude Code uses its native installer and updater, outside Homebrew.
The fast lane for Codex, additional entries in `fast-brew.txt`,
the macOS update lane, and the existing hold/exclusion files retain their roles.
The fast lane exempts only the listed package's own release from the waiting
period. It upgrades through the same guard as the delayed lane: every
dependency the upgrade brings must be age-qualified, and the library check
above applies. A dependency whose newest release is younger than seven days
goes as an earlier release when one satisfies the package's bottle; otherwise
the package waits. Until 28 Nov 2026 it ran a bare `brew upgrade`, and upgrading
yt-dlp installed curl-impersonate half a day after its release.
The delayed lane does not prevent applications from using their own updaters.

Codex updates do not wait for running sessions to exit. Normal shell and Emacs
launches use `shell/shims/codex`, which runs a retained immutable copy of the
installed Homebrew package. Existing sessions keep their signed executable and
resources when Homebrew removes its predecessor; new sessions select the new
release. The Chrome helper's `CODEX_CLI_PATH` uses the same launcher. Direct
launches through `/opt/homebrew/bin/codex` bypass this protection. See
`shell/README.org` for runtime storage and retention details.

Both Homebrew lanes hold back a package whose LuLu allow rule is tied to its
versioned path and has no directory rule (`bin/lulu-directory-rules check`),
because upgrading it would raise a LuLu alert on every connection
(`claude/context/lulu-firewall.md`). The delayed lane alerts about held
packages through `launchd-heartbeat`, and both lanes send the `personal-updates`
heartbeat after a successful run (`claude/context/alerting.md`).

Every finding below that this README calls an alert (held or broken upgrades,
lagging taps, failed advisory or whatsmeow updates) is sent as a report: an
email headed "To do: personal-updates", since each is Pablo's to fix but not
within hours (`alerting.md`, "Channels", 2026-12-04). Early installs of fixed
releases are notices, also by email. Only a run that fails outright reaches
Telegram, through its withheld heartbeat.

## whatsmeow lane

wa-archive (`~/repos/wa-archive`) is built on whatsmeow (`go.mau.fi/whatsmeow`),
which has no releases, only commits on `main`, and WhatsApp rejects clients
that fall too far behind it. The scan and delayed jobs each run a whatsmeow
lane first, so a failure in either lane does not stop the other.

The scan asks the Go module proxy for the newest commit on `main`
(`go list -m -json go.mau.fi/whatsmeow@main` in a throwaway module under
`/private/tmp`) and records each commit newer than `go.mod`'s with its commit
time and when it was first seen, in
`~/.local/state/personal-updates/whatsmeow.json`. It does not touch wa-archive.

The delayed job takes the newest recorded commit newer than `go.mod`'s whose
commit time and first sighting are both at least seven days old; taking the
newest aged commit, not the newest commit, keeps a busy upstream from
restarting the wait forever. It runs `go get` and `go mod tidy` for that commit
on a temporary copy of wa-archive's `HEAD`, and goes ahead only if every module
version the update adds to `go.mod` or `go.sum` (a version whose code joins a
`go.sum` that held only its `go.mod` counts), and any changed `go` or
`toolchain` line, was published at least seven days ago, by the proxy's time
(`go list -m -json MODULE@VERSION`; Go versions by their
`golang.org/toolchain` module). Otherwise it defers, naming them. All Go
commands run with `GOTOOLCHAIN=local`: a commit that needs a newer Go defers
until Homebrew's delayed lane brings one, rather than downloading an unaged
toolchain.

It also defers while wa-archive is not on `master` or has uncommitted or
untracked files, because `install.sh` would deploy them. Deferrals are logged
and printed, not alerted, like the Homebrew lane's. When the update qualifies,
the job checks that a signed commit can be made, writes the resolved `go.mod`
and `go.sum` into wa-archive, runs `go test ./...` and `./install.sh` (which
rebuilds and restarts the daemon, and itself restores the previous binary
unless the new one connects), and commits both files as "Update whatsmeow to
VERSION". If any step fails it restores `go.mod` and `go.sum` and alerts
through `launchd-heartbeat` (monitor `personal-updates`). A failure after
`install.sh` succeeded (the commit) leaves the new binary running on the old
`go.mod`; the alert says which step failed.

When WhatsApp reports the client outdated, wa-archive alerts with the command
to run, which takes `main` at once:

```sh
bin/personal-updates whatsmeow --waive-age
```

The waiver covers whatsmeow and its author's other `go.mau.fi/` modules, such
as `go.mau.fi/util` and `go.mau.fi/libsignal`, whose same-day releases a fresh
whatsmeow usually needs (Pablo, 2026-11-19: a real dry run deferred on
`go.mau.fi/util`). Every other module, and the Go line, must still have aged,
and the command names any that have not. `bin/personal-updates whatsmeow`
without the flag runs only the nightly whatsmeow lane. Either command exits
nonzero when it defers or fails.

`delayed --dry-run` and `whatsmeow --dry-run` print the lane's report
(`current`, `candidate`, `changes`, `deferred` or `waiting`) without writing
state or logs, touching wa-archive or alerting. They still resolve the update
on the temporary copy, which downloads modules into the Go module cache.
