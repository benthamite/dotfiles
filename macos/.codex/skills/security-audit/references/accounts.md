# Online accounts, breach exposure, and recovery

This domain assumes an attacker who never touches the Mac: one who replays
breached passwords, phishes, abuses account recovery, or takes over a phone
number. State which accounts and email addresses are in scope before checking.
Employer-administered settings (Epoch, Forethought) are out of scope; check only
what Pablo's own user pages show, and name any admin-only control as not checked.
An organization Pablo administers alone is his own account under another name
and is in scope: see "Organizations administered alone".

Every check here is read-only. Do not change a setting, sign out a session or
device, remove an app grant, edit forwarding or filters, rotate a password, or
complete a security-checkup action. Load `chrome-use` before the first browser
step. Account security pages are sensitive sites: request one-time access, not a
permanent grant. A re-authentication prompt is Pablo's step; never type or
autofill his password. Never reveal, copy, or screenshot a password, recovery
code, or Secret Key, and never submit a password to a breach checker.

## Account tiers

Rank account findings and their TODOs by what a takeover reaches:

1. **Root:** each mailbox, the Apple Account, a Microsoft account that signs
   in to a Windows computer, the 1Password accounts, GitHub, registrars for
   domains that receive mail, the phone number, and the phone that holds
   second factors.
2. **Money:** banks, payment apps, brokers, crypto exchanges, and cloud or AI
   providers that bill a card or hold API keys that can run up charges.
3. **Identity:** national tax and identity portals and health records.
4. **Communication:** messaging apps and social accounts. A takeover lets an
   attacker impersonate Pablo to his contacts, a common opening for scams
   aimed at them, so do not rank these as low value.
5. **Everything else.**

AI providers also hold work data and conversation history; rank one by the
higher of its billing and data exposure.

## Reset graph and root accounts

- Inventory the email addresses from existing configuration (mail contexts, git
  identities, `service-access.md`, `google-services.md`) rather than guessing.
- Build the reset graph: for each root account (each mailbox, Apple Account, the
  1Password accounts, GitHub, and the registrar/DNS for any domain that receives
  mail), record which mailbox or phone number can reset it and which second
  factors it accepts. The finding is the shortest takeover path: a single phone
  number or mailbox that reaches everything, a cycle in which each account can
  recover the other, or a recovery address on a lapsed or shared domain.
- Ask where each root account's backup codes are kept, by kind of place only.
  Codes in the same vault as the password are no independent way back in if
  the vault is lost or taken. Codes in a file in a synced folder make that
  cloud account a path to every account whose codes it holds: add the edge to
  the graph. Paper kept apart from the phone is the independent copy.
- Record which address signs in to each root and money account. An address
  published on his site, profiles or commits is the one phishing and reset
  attempts target, and the one breaches list. A published address that also
  signs in to and recovers root accounts is optional hardening, not a finding;
  the remedy is an unpublished address or alias used only for those sign-ins.
  Do not recommend withdrawing an address he publishes on purpose.
- A domain whose registrar account is taken over means the attacker controls
  mail for that domain and can reset every account that uses it. Check registrar
  2FA and transfer lock where Pablo's own account pages show them. Find the
  registrar account that actually holds a domain from its renewal notices
  before asking Pablo to sign in; one person can have several registrar
  accounts, and an empty domain list means the wrong one.

## Account discovery

Configuration names only the accounts tools use; it misses the rest. Search
each personal mailbox in the inventory above with `gmail.py query` (per
`service-access.md`; it prints sender, date and subject only) for
account-lifecycle mail: welcome or verify-your-address messages, new sign-in
and new-device alerts, security alerts, password resets, and 2FA changes.
Never fetch a message body. Group the results by sender domain, rank the
senders by the tiers above, and compare them with vault item titles. Add any
root account found this way to the reset graph.

- **An account Pablo does not recognize** is an identity-fraud lead: ask him
  first. If he did not open it, report a High finding. The next steps are
  Pablo's, outside the audit: contact the provider, and check credit records
  for products opened in his name. In Argentina (checked 2026-11-15) that
  means the BCRA Central de Deudores lookup by CUIT (24 months, updated
  monthly), the free Mi Nosis app, and Veraz's free access request (once every
  six months). Argentina has no credit freeze or fraud alert; a false record
  is contested with a police or court complaint and a claim to the lender,
  escalated to the BCRA after 10 business days. Veraz's free alerts, which
  email when his report is consulted or changes, are optional hardening.
- **A dormant account** (no sign-in mail for years, or a site Pablo no longer
  uses) is better closed than rotated: a closed account cannot be taken over.
  Recommend closing it; closing is remediation.
- **An account with no vault item** is an unknown: its password may be reused
  or stored elsewhere. Report it; do not ask Pablo to sign in during the audit.

## Breach exposure

- Search each address with Have I Been Pwned's free website search in the
  browser. The `breachedaccount`, paste, and stealer-log APIs need a paid key; do
  not buy one. Stealer-log and paste coverage are not checked unless an existing
  subscription provides them. Treat stealer-log hits as higher priority than
  ordinary breaches, because they imply malware on some device that held the
  session or password.
- For each breach record its name, date, and data classes. A breach that leaked
  only a phone number, address, or birthday still matters: it supports phishing
  and SIM-swap attempts, which links it to the phone-number checks below.
- Match each breached site to vault items by title only. Whether the password
  changed after the breach comes from Watchtower's compromised-website report,
  not from opening the item. A breached site with no vault item is an unknown:
  the account may be abandoned, or its password may be stored somewhere else.

## Vault hygiene

- Read [password managers](password-managers.md) first: it says, for the
  manager the owner uses, who can read the vault's metadata, where its own
  password report is, and which account controls to check. Everything below
  written for 1Password applies to another manager through its entry there:
  its own report takes Watchtower's place, and the manager's account is a
  root account. With no password manager at all, that is the finding:
  ask where passwords are kept, by kind of place only.
- For each 1Password account in `op-desktop account list`, read Watchtower's
  counts and item titles for compromised websites, vulnerable passwords, reused
  passwords, weak passwords, and available-but-unused two-factor authentication.
  Watchtower uses Have I Been Pwned data. Do not open an item's details or
  reveal a field to confirm a finding. If Watchtower is disabled in settings,
  report it as not checked instead of enabling it. The 1Password web app ends
  its session when its tab navigates by URL. Its vault and Watchtower views are
  also masked from agent page reads and screenshots by the credential-page
  policy, so Watchtower is Pablo's step: ask him for the counts and the
  root-account titles in each category instead of asking him to sign in.
  He shares counts and item titles only, typed or as a screenshot of the
  Watchtower list. Decline a vault export: it holds every password. Delete
  a screenshot he shares once its counts and titles are recorded.
- Prioritize reused and compromised passwords on root accounts. A reused password
  on a low-value site is low severity unless that password also protects a root
  account.
- Ask which accounts Pablo shares with another person, and how the password
  reached them. For shared vaults, ask for vault names and member names only.
  A shared account is as safe as the other person's devices, and a password
  sent by message or email stays in both histories. A root or money account
  shared outside a vault is Medium; a vault member who no longer needs access
  is cleanup.
- **A second store.** With a dedicated manager in use, check whether each
  browser still offers to save passwords, and ask how many it holds (the
  count only). Passwords a browser keeps are a second vault that no report
  covers, synced through the browser's account. That is cleanup, and Medium
  when a root or money password sits there.
- **Leftover exports.** Moving between managers leaves export files. Look
  for them by file name only, with `mdfind -name` for names such as
  `Chrome Passwords.csv`, `Passwords.csv`, `logins.csv`, `.1pux` and
  `bitwarden_export`; never open one. A plaintext export in Downloads or a
  synced folder is High: it holds every password, readable by any code
  running as Pablo and by the cloud account. Deleting it is remediation.
- **The manager on the phone.** Ask whether the manager is installed on the
  phone and set as its autofill provider. Without it, passwords are typed or
  pasted there, and the autofill signal the habits reference relies on is
  missing on the device where most links are opened. Low.

## Root-account controls

- **Google** (each personal account; work accounts only where the user pages
  allow it): the Security Checkup, 2-Step Verification methods (passkeys,
  security keys, authenticator, SMS), recovery phone and email, signed-in
  devices, third-party connections with Gmail or Drive access, and app passwords.
  In Gmail settings, check forwarding addresses and filters that forward,
  delete, or skip the inbox; on the "Accounts and Import" tab ("Accounts"
  on some accounts), the delegates under "Grant access to your account",
  who can read, send and delete mail, and the "Send mail as" addresses;
  and on "Forwarding and POP/IMAP", whether POP download is on, which lets
  a client holding an app password pull every message. These are how an
  attacker keeps reading or sending mail after losing the password. Advanced Protection is optional hardening. Mention its
  app-password and third-party compatibility costs, and never enroll during an
  audit.
- **Apple Account:** trusted phone numbers, signed-in devices, whether a
  recovery contact or recovery key is set, and whether security keys are
  registered (Sign-in & Security > Two-Factor Authentication > Security
  Keys). The apps and sites that use Sign in with Apple are listed under
  [name] > Sign in with Apple: each is an account the Apple Account
  recovers, so add the edges to the reset graph, and one he no longer uses
  is cleanup.
- **Microsoft account** (when a Windows computer, OneDrive or Xbox signs in
  with one): the sign-in methods and recovery addresses on its security
  page, signed-in devices and recent activity. It also holds the BitLocker
  or device-encryption recovery key of each Windows computer signed in
  with it, so whoever takes the account can unlock a stolen laptop's disk.
- **1Password:** account two-factor status, authorized devices, whether a
  recovery code is set up, and whether an Emergency Kit exists. Ask Pablo two
  questions, never for the secrets themselves:
  - Is the account password used anywhere else? High if it is.
  - Where are the Emergency Kit copies, by kind of place only? 1Password
    itself suggests a printed copy, a personal cloud copy and one with a
    trusted person. The exposure is a copy with the account password written
    in that sits in a synced, shared or emailed location: it holds both
    secrets together. Never locate or open a kit.
  - If the account uses an authenticator code as its second factor, where
    does that code's secret live? A secret stored only inside the vault it
    protects, or only on the phone, is lost with them; the recovery code or
    a second registered factor is the way back.

  Key derivation is fixed by 1Password and passkey unlock is a closed beta
  (checked 2026-11-15), so neither is a finding.
- **Another password manager:** the account controls listed for it in
  [password managers](password-managers.md), and the same two questions,
  put for its own main password and recovery material.
- **GitHub:** 2FA methods, SSH and signing keys, tokens, OAuth and GitHub App
  grants, and sessions, read through `gh api` metadata endpoints or the settings
  pages. Never print token values. Deploy keys belong to a repository, not
  the account, and do not appear among his SSH keys: list them per
  repository he owns (`gh api repos/OWNER/REPO/keys`, titles and
  `read_only` only). A read-write deploy key nobody uses is Medium.

## Hardware security keys and passkeys

Having no hardware key is optional hardening ([machine](machine.md),
"Authentication and recovery"). When Pablo has any, they are recovery
material as well as a second factor. Ask, and read the registered keys from
each root account's sign-in page:

- **Inventory.** How many keys he has, and which root accounts each is
  registered on. An account page lists keys by the name given at
  registration; ask him to match names to physical keys.
- **A spare.** Every account that accepts one key should have a second one
  registered. With a single key, losing it either locks him out or sends
  him back through whatever weaker path the account kept, and that path is
  then the account's real strength. Medium. The Apple Account will not
  accept fewer than two.
- **A PIN on each key.** A key with a FIDO2 PIN cannot be used for passkey
  sign-ins by whoever finds it. Some password-plus-key sign-ins need only a
  touch, so the PIN does not replace keeping the key safe. Ask whether one
  is set and where it is recorded, by kind of place only. None is optional
  hardening.
- **Where the keys are.** Keys all kept in one place are lost together. A
  key kept outside the home is optional hardening, on the same reasoning as
  an off-site backup.
- **The spare works.** Ask when the spare last signed in to something. A
  spare that was never tested, or was not registered on accounts added
  since, is found out at the worst moment. The yearly audit asks again.
- **Where passkeys live.** For each root account, record what holds its
  passkeys: a synced store (iCloud Keychain, Google Password Manager, the
  password manager) or one device. A synced store is restored through its
  own account, so that account sits above every passkey it holds in the
  reset graph. A passkey on a single device with no second method is lost
  with the device: Medium on a root account.

## Money, identity and communication accounts

Check these after the root accounts, in tier order, from Pablo's own settings
pages or his answers:

- **Money:** second factor and its method, the recovery email and phone (they
  belong in the reset graph), and whether the password is unique. Also:
  - alerts for sign-ins, transfers, and changes to contact details or payees:
    on, and delivered where Pablo sees them. A mail filter that files them
    away disables them;
  - per-day and per-transfer limits, and how much sits in payment apps that
    move money instantly. Money that moves slowly limits what a takeover can
    drain;
  - every app, aggregator, AI tool or automation connected to the account,
    Pablo's own included, and whether its access can move money or only read.
    A connection that can move money and does not need to is High;
  - the method behind the second factor. SMS as the only factor on a money
    account is Medium, and High where the carrier offers no SIM-swap lock.
    After a passkey or key is added, check whether SMS or a password-only
    path is still accepted: a fallback left in place is the account's real
    strength, as on root accounts;
  - for a brokerage or pension account, whether the institution offers a
    lock on moving the whole account to another firm, and whether it is
    on. Check the institution's own page for what the lock covers: some
    stop transfers to another broker, others only electronic withdrawals.
    A free lock left off is Medium. Where none exists, transfer alerts are
    the control;
  - what a caller must give to act as Pablo by phone. Ask whether each bank
    and broker lets him set a verbal password or phone PIN, and whether he
    has. Where a caller is verified by date of birth, address or the last
    digits of a card, compare those with the public-data check below.
    Optional hardening, and Medium when the proof asked for is public.

  For cloud and AI providers, also API keys by name and age, spend limits or
  alerts, and connected apps.
- **Self-custody crypto wallets:** a wallet whose keys Pablo holds himself
  has no account, reset path or second factor. Whoever has its seed phrase
  (12, 16, 24 or 25 words, depending on the coin and wallet) can spend
  everything in it from any device, and losing every copy loses the funds.
  Ask Pablo; never ask for the seed, view key or wallet password, and never
  read wallet files, keychain items or a password-manager item that holds
  them. Record:
  - where each copy of the seed is kept. A copy in a synced file, email, chat,
    photo or note is High. A copy in a password manager is reachable through
    that account, so it moves the wallet into the root tier; record it rather
    than rating it. A single copy, or copies all in one place, is Medium,
    since loss is as final as theft;
  - what signs transactions: a hardware wallet keeps the spending key off the
    computer; a software wallet on the everyday Mac or phone exposes it to
    whatever runs there. A software wallet holding more than Pablo would
    accept losing to malware is optional hardening, not a finding;
  - where the wallet app came from and whether its signature or hash was
    checked against the project's published one. An app from a search ad,
    app-store lookalike or unofficial site is High;
  - which services hold a view key or extended public key. These cannot
    spend, but they show the wallet's transactions, so a service Pablo no
    longer uses is Low.

  Any message, site or support contact that asks for the seed or asks him
  to move funds for a "migration" or "upgrade" is a theft attempt; see the
  habits reference.
- **AI providers:** the same, plus who else is in the organization or workspace
  and which connectors reach Pablo's mail, drive or code.
- **Identity:** whether the national tax and identity portals use a second
  factor, and which phone or email recovers them. In Argentina, ARCA's Clave
  Fiscal level 4 adds the Token ARCA app as a second factor; Mi Argentina
  documents none, so its password and recovery address carry it alone.
- **Accounts not yet claimed.** The checks above cover accounts Pablo has.
  Ask which accounts exist in his name that he has never registered online:
  the social-security or pension agency, the tax agency, a pension or
  retirement plan from a past employer, a health insurer, a utility. Where
  registration needs only identity numbers and facts a breach or public
  record supplies, whoever registers first controls the account. One that
  pays out or holds money is Medium. Registering is remediation and
  Pablo's step. In the United States: my Social Security (SSA says an
  account "takes away the risk of someone else trying to create one in
  your name"), the IRS online account, and each 401(k) or 403(b) plan.
- **Locks against identity misuse.** For each country where he files taxes
  or can work, check on the agency's current page whether it offers a lock
  against someone else using his identity number, and whether it is on. A
  free one left off is Medium. In the United States: the IRS Identity
  Protection PIN, open to anyone with an SSN or ITIN, new each year, which
  stops a return being filed under his number; and E-Verify Self Lock,
  which stops the number being used in an employment check and has to
  come off before he starts a job with an employer that uses E-Verify.
- **Credit files:** ask Pablo in which countries he has a credit file. For
  each, check on the regulator's or bureaus' current pages what the country
  offers against credit opened in his name (a freeze, a fraud alert,
  monitoring) and whether it is on. Argentina offers no freeze (see account
  discovery). A free freeze left off is Medium. In the United States a
  freeze is free at Equifax, Experian and TransUnion, and each is placed
  separately. Four more agencies keep files a freeze there does not cover:
  Innovis (credit), ChexSystems (new bank accounts), NCTUE (phone and
  utility accounts) and LexisNexis Risk Solutions. Those left unfrozen are
  optional hardening.
- **Communication:** second factor and recovery for each social account.
  WhatsApp two-step verification (now a password; older accounts may still
  have a 6-digit PIN) and its recovery email, and Signal's Registration Lock.
  Telegram's Two-Step Verification (Settings > Privacy & Security) matters
  more: its ordinary chats are kept on Telegram's servers, so a new sign-in
  also gets the history.
  Without them, whoever receives the SMS registration code, for instance after
  a SIM swap, takes over the account and its contacts. As optional hardening,
  ask whether Pablo and his family have agreed how to verify an urgent request
  for money or codes by phone or message, such as calling back on a known
  number or a code word: a cloned voice makes a familiar voice no proof.

## Messaging apps

Registration takeover is covered above. This section covers who else can read
the messages. List the messengers Pablo uses and what each carries, then ask
him for each view below. Never unlink a device or change a setting.

- **Encryption.** Record whether a messenger's ordinary chats are end-to-end
  encrypted. WhatsApp's and Signal's are. On Telegram only Secret Chats are;
  its private and group chats are readable by Telegram's servers. Sensitive
  conversations in a messenger without end-to-end encryption are Low; the
  remedy is to move those conversations. The checklist also asks for
  open-source messengers only. Record which are, and do not report a
  closed-source end-to-end encrypted messenger he relies on as a gap.
- **Linked devices.** WhatsApp: Linked devices, up to four; each receives a
  copy of recent history, works while the phone is offline, and is logged out
  after 30 days unused. Signal: Settings > Linked devices, up to five,
  unlinked after 45 days unused. Telegram: Settings > Devices; its FAQ
  documents no automatic expiry. A linked device Pablo does not recognize is
  Critical, like an unknown signed-in device on a root account. One he no
  longer uses is cleanup. The checklist advises against desktop and web
  companions; do not recommend unlinking one a workflow depends on. Record
  each linked session on the Mac, and any local archive of messages, as an
  asset that code running as Pablo can read.
- **Backups.** WhatsApp: Settings > Chats > Chat backup > End-to-end encrypted
  backup. A backup in Google or iCloud storage is end-to-end encrypted only
  when he has turned that on. Without it, the cloud account can restore the
  whole history: Medium, and an edge in the reset graph. Signal's Secure
  Backups are opt-in and end-to-end encrypted under a recovery key; ask where
  the key is kept, by kind of place only.
- **Security notifications.** WhatsApp: Settings > Account > Security
  notifications, set per device. A notice that a contact's code changed is
  the visible sign that their account moved to another phone, as after a
  takeover. Signal always shows safety-number changes. Off is optional
  hardening.
- **Group adds.** WhatsApp: Settings > Privacy > Groups. The default,
  Everyone, lets a stranger add him to a group, a common opening for scams.
  Optional hardening.
- **Who can find him.** Signal: Settings > Privacy > Phone Number, "Who can
  see my number" (Nobody by default) and "Who can find me by my number"
  (Everybody by default). Found by number confirms to a stranger that the
  number is his and on Signal: Low, like a profile findable by phone.
- **Disappearing messages.** Signal: Settings > Privacy > "Default timer
  for new chats". Messages that expire are not there for a linked device,
  a seized phone or a backup to give up. No timer is optional hardening;
  do not recommend one over history a workflow or archive depends on.
- **Presence.** Read receipts, last seen and typing indicators are
  preferences. Do not report them.

## Social accounts and public exposure

The second factor and recovery of each social account are covered above.
This section covers what else can act through an account, and what the
accounts tell an attacker.

- **Connected apps.** Read the page listing third-party apps with access.
  Google: `myaccount.google.com/linkedapps`. X: Apps and sessions > Connected
  apps. Facebook: Settings > Apps and websites. LinkedIn: Settings & Privacy >
  Data privacy > Other applications > Permitted Services. Instagram: Apps and
  websites, in its settings. An app Pablo no longer uses that can post or
  read messages is Medium: a breach of its vendor acts as him. One that can
  only read his profile is cleanup. An app he does not recognize on a root
  account is Critical (severity guidance).
- **Sign in with another account.** An account opened through "Sign in with
  Google" or another provider is recovered by that provider's account: add
  the edge to the reset graph. Google's linked-apps page has a filter that
  lists them. The checklist advises against such sign-ins. Do not report one
  that hangs off an account with a strong second factor; report Medium when
  the provider account has no second factor or only SMS.
- **Audience settings.** For each social account, record who can see posts,
  the contact list, and his phone and email, and whether the profile can be
  found by phone number or email address. Lookup by phone number confirms to
  a stranger which number is his: Low.
- **Public data.** Read his public profiles and site as a signed-out visitor
  and search his name. List which of these are public: date of birth, phone
  number, home address, identity or tax numbers, family members, employer,
  travel plans. Then compare the list with what his carrier, banks and
  account-recovery flows accept as proof of identity. A public datum that a
  provider on a root path accepts as proof is Medium, linked to the
  phone-number checks below. Anything else public is optional hardening. A
  search sends its terms to the search engine: get Pablo's agreement to
  search his name before the first query, and never search a phone number,
  address or identity number.
- **People-search listings.** Record any listing site the search finds.
  Asking for removal is remediation. Removed listings come back as brokers
  buy new data, so the yearly audit searches again whatever the profile
  says.
- **Domain registration records.** For each domain he owns, read the public
  registration record (see "Domains Pablo owns"). A record that shows his
  name, home address, phone or personal email is public data of the same
  kind; most registrars offer privacy or redaction at no cost.

## The second-factor phone

The phone that receives SMS codes, runs the authenticator or holds passkeys is
a root device: whoever unlocks it, or reads its lock screen, receives most
second factors. Its settings cannot be read from the Mac. Ask Pablo for each
item below; one he cannot answer is not checked, and an unchecked phone goes in
the summary as an unverified high-risk item.

- **Updates:** the phone still gets security updates (the maker's current
  support page gives the end date) and installs them; one that no longer does
  is High, as it holds the second factors.
- **Screen lock:** a PIN of six or more digits or a password. Google recommends
  either over a pattern, which has fewer combinations and is easier to guess.
- **Theft protection** (Android: Settings > Google > All services > Theft
  protection): Theft Detection Lock, Offline Device Lock, Remote Lock, and
  Identity Check where the device supports it. On an iPhone, Stolen Device
  Protection.
- **Lock-screen notifications:** sensitive content hidden (on a Pixel,
  Settings > Notifications > Notifications on lock screen > Show sensitive
  content off). Otherwise a thief holding the locked phone reads SMS codes and
  can reset any account where SMS is a factor.
- **Authenticator backup:** Google Authenticator signed in to a Google Account
  syncs its codes there, so that account can restore every code it holds and
  belongs in the reset graph above them. Google documents encryption in transit
  and at rest, not end-to-end. Codes kept only on the device are lost with it
  unless each account has backup codes. Record which applies.
- **SIM PIN:** optional hardening against use of a stolen SIM (see below for
  what it does not cover).
- **Encryption:** every Pixel, and every phone that shipped with Android 10
  or later, encrypts its storage by default. The data is protected only by
  the screen lock, so a weak lock is the finding, not encryption. Ask about
  encryption only for an older phone.
- **Finding and erasing:** Android: Settings > Security > Find Hub (formerly
  Find My Device), "Allow device to be located". It locates, locks ("Mark as
  lost") and factory-resets a phone that is on, online and signed in to a
  Google Account. iPhone: Settings > [name] > Find My. Off is Medium: a lost
  phone that holds the second factors cannot be locked or wiped. Erasing it
  means signing in to that account from another device, so check that a
  second factor for the account exists off the phone.
- **App sources:** Google Play Protect (Play Store > profile > Play Protect >
  Settings, "Scan apps with Play Protect") is on by default; off is Medium.
  Settings > Apps > Special app access > Install unknown apps lists which
  apps may install others. An alternative store Pablo chose is recorded with
  what he installs from it. A browser, messenger or file manager allowed
  there is Medium: one tap on a downloaded file installs it.
- **Special access:** ask for the apps listed under Accessibility,
  "Notification read, reply & control", Device admin apps and Display over
  other apps, and those holding SMS in the Permission manager. Google's own
  warning for Accessibility is that the app "can read content on your screen
  and interact with apps on your behalf"; notification and SMS access read
  every code that arrives. An app there that Pablo does not recognize or need
  is High on this phone. Location, camera, microphone and contacts held by
  apps with no use for them are Low.
- **App count:** unused apps are removed, and "Pause app activity if unused"
  is on for the rest. Cleanup.
- **App and system-component updates:** apps update automatically (Android:
  Play Store > profile > Settings > Network preferences > Auto-update apps;
  iPhone: Settings > App Store > App Updates), and on Android the Google
  Play system update, a separate date from the Android security update
  (both under Settings > About phone > Android version), is recent. Updates
  off is Medium: the browser and messengers are where exploits land.
- **Security delay** (iPhone): under Stolen Device Protection, "Require
  Security Delay" is Always, not the default "Away from Familiar
  Locations". A thief who watched the passcode typed often acts where the
  phone was taken, which may be a familiar place. Optional hardening.
- **Backup:** whether the phone is backed up at all, where, and when it last
  finished (iPhone: Settings > [name] > iCloud > iCloud Backup; Android:
  Settings > Google > All services > Backup). No backup is Medium when the
  phone holds the only copy of authenticator secrets, photos or messages.
  The backup is also a path to the data: an iCloud backup is end-to-end
  encrypted only with Advanced Data Protection on, a backup made to a
  computer only when "Encrypt local backup" is ticked, and Google's only
  in part, under the screen lock (photos in Google Photos are not). Record
  which applies; the account that can restore it sits in the reset graph.
- **Hardened mode:** Lockdown Mode on an iPhone (Settings > Privacy &
  Security > Lockdown Mode; it is turned on per device, so the Mac's
  setting says nothing about the phone) and Advanced Protection on Android
  (Settings > Security & privacy > Advanced Protection, "Device
  protection"). Recommend it when the habits interview records elevated
  risk; otherwise optional hardening. Never turn either on during an audit.
- **Browser:** the phone's browser gets the content-blocker check from
  [machine](machine.md). Before recommending or accepting a blocker, check
  its publisher against the project's own site: stores carry copycats under
  near-identical names.
- **Stalkerware:** required when the habits interview says someone else knows
  the PIN or has had the unlocked phone, optional otherwise. Ask about apps
  he did not install, the special-access lists above, an unknown fingerprint
  or face, cloud backup turned on by someone else, and battery or data use
  with no explanation; some stalkerware shows none of these. On an iPhone,
  also Safety Check (Settings > Privacy & Security) and Settings > General >
  VPN & Device Management for profiles. A suspected case is High. Do not
  remove anything: removal can alert whoever installed it and destroys
  evidence. Pablo decides the next step, from another device.
- **Other phones and tablets** signed in to a root account get the same
  questions.

## Phone-number exposure

List the root accounts where SMS or a phone call is a second factor or a
recovery path. That number is only as safe as the carrier's port-out and
SIM-replacement protections, which vary by country, carrier and plan.
Carrier protections cannot be verified from here; ask Pablo for each such
number:

- its country, carrier and plan type;
- who holds the account: on a family or corporate plan the account holder,
  not Pablo, can request a replacement SIM or a port, so that person and
  their carrier account become part of the reset graph;
- which port-out or SIM-replacement protections the carrier offers and which
  are on. Check the carrier's current page for what exists; do not assume a
  port-out PIN does. In Argentina (checked 2026-11-15) Claro, Movistar and
  Personal document no lock a customer can set. ENACOM requires carriers to
  re-check identity biometrically before changing a SIM, and a port needs a
  4-digit PIN sent by SMS, which the holder of a postpaid account can direct
  to another of its lines. The account holder (titular) is therefore the
  person who matters;
- whether the carrier account has its own PIN or passcode for callers and
  transfers, unique and recorded in the vault. A PIN that is the default,
  a birth date or the last digits of the number is Medium;
- whether a lock the carrier offers was turned back on after his last SIM,
  eSIM or phone change. Such locks have to come off for the change, and
  stay off until someone turns them on again.

In the United States (checked 2026-12-05) the three large carriers offer
free locks: Verizon's Number Lock (ports) and SIM Protection (SIM changes),
T-Mobile's Port Out Protection and SIM Protection, set per line, and AT&T's
Wireless Account Lock. FCC rules require every carrier to offer such locks
at no cost from 17 and 18 December 2026. A free lock left off, with SMS on
a root or money account, is High.

A SIM PIN stops someone using a stolen SIM card in another phone. It does not
stop the carrier issuing a replacement SIM to an attacker, so do not accept it
as SIM-swap protection. Where the carrier offers no lock, the remedy is to take
SMS off root accounts. SMS as a fallback next to a passkey still leaves the SMS
path open.

## Domains Pablo owns

A domain that receives his mail is a root asset: whoever controls it resets
every account that uses it. List every domain he owns from his registrar
accounts and renewal notices, including those that carry no mail. Most of
the state below is public. Read it with `dig` and `whois`, which send only
the domain name; read the rest on the registrar's and DNS host's pages.
Registries are no longer required to run WHOIS (except for .com, .name and
.post); where `whois` returns nothing, use RDAP:
`curl -Ls https://rdap.org/domain/DOMAIN`.

- **Renewal.** Auto-renew on, a payment method that has not expired, and
  the expiry date. A lapsed domain can be registered by anyone, who then
  receives its mail. Auto-renew off or a dead card on a domain that
  receives mail is Medium, and High within 60 days of expiry.
- **Transfer lock.** The registration record (`whois DOMAIN`) lists the
  status `clientTransferProhibited` when the registrar's lock is on. Off is
  Medium. A registry lock, which some registries sell on top, is optional
  hardening for the domain his main mailbox uses.
- **Contact addresses.** The registrar account's email and the registrant
  contact should not be addresses on the domain itself: when the domain
  breaks or is taken, renewal and security notices go with it, and the
  account that could fix it is recovered through the thing that broke. On
  the domain is Medium, and a cycle in the reset graph.
- **Mail authentication**, for a domain that sends mail. SPF: `dig +short
  TXT DOMAIN` shows exactly one record starting `v=spf1`. DKIM: a record at
  `SELECTOR._domainkey.DOMAIN`, with the selector taken from the
  `DKIM-Signature` header of a message he sent (Google Workspace's default
  is `google`). DMARC: `dig +short TXT _dmarc.DOMAIN` shows a policy of
  `quarantine` or `reject`. Without DMARC, or with `p=none`, anyone can
  send mail that shows his address to his contacts, banks and employer:
  Medium. Moving from `none` to `reject` is remediation with its own
  pitfalls ([remediation](remediation.md)).
- **Domains that send no mail.** `v=spf1 -all` and a DMARC record with
  `p=reject` tell receivers to refuse mail claiming to come from them.
  Missing is Low.
- **DNSSEC, CAA and MTA-STS.** `dig +short DS DOMAIN` (DNSSEC is on when a
  DS record exists), `dig +short CAA DOMAIN` (which certificate authorities
  may issue for it), `dig +short TXT _mta-sts.DOMAIN` and `dig +short TXT
  _smtp._tls.DOMAIN` (encrypted delivery of inbound mail, and reports about
  it). Each missing is optional hardening.
- **Stale records.** The full list of records is on the DNS host's page;
  nothing public lists it. For each record that points at a service run by
  someone else (a CNAME to a hosting, storage or SaaS address), confirm the
  service still exists and is his. A record left pointing at a service he
  closed lets whoever opens that address at the provider serve pages, and
  obtain certificates, under his domain: High.

## Organizations administered alone

This applies when Pablo is the only administrator of a Google Workspace
domain or a GitHub organization. Read the admin pages in the browser,
changing nothing. An organization with other administrators or staff needs
an administrator's review that this skill does not provide: say so, and
check only the items below that concern his own admin account.

- **The admin account.** Google advises giving a super administrator a
  second account for daily work. Record whether his daily mailbox is the
  super administrator: if it is, one phished session holds the whole
  domain, its mail routing and every user's data. Optional hardening. Its
  second factor is checked as a root account's.
- **The way back in.** A sole super administrator who is locked out
  recovers through the account's recovery email or phone, and failing that
  by adding a record to the domain's DNS. So the recovery email must not be
  an address on the domain, the DNS host and registrar accounts must not be
  recovered through a mailbox on the domain, and super admin self-recovery
  (Security > Authentication > Account recovery) stays on: Google
  recommends turning it off only where there are several super
  administrators. A cycle here is Medium. Also record the secondary contact
  email for billing notices (Account > Account settings); it should be
  outside the domain.
- **Apps and delegation.** Security > Access and data control > API
  controls lists the third-party apps that have accessed the domain's data
  and the domain-wide delegation clients, each of which can act as any
  user. A delegation client Pablo does not recognize is Critical; one no
  longer used is Medium.
- **Alerts.** Under Rules, filtered to "System defined", "Suspicious
  login" is active by default and "User granted Admin privilege" is not.
  Record which are on and that their email reaches a mailbox he reads.
  Off is Low.
- **Sharing and export.** The Drive default for new files (Apps > Google
  Workspace > Drive and Docs > Sharing settings) and whether Takeout is
  allowed (Data > Data import & export > Google Takeout), which lets one
  session copy everything at once. Record both; optional hardening.
- **GitHub organizations he owns.** List them with `gh api
  user/memberships/orgs` (role `admin`). For each: whether "Require
  two-factor authentication for everyone in your organization" is on,
  whether third-party application access is restricted (the default for a
  new organization), and the members and outside collaborators. A member
  or collaborator with write access whom he does not recognize is
  Critical; two-factor not required, with other members, is Medium.

## Losing an account

The checks above lower the odds of a takeover or lockout. These two decide
what it costs.

- **A plan.** Ask whether Pablo has a short note of what to do when an
  account is taken: the fraud numbers of his carrier and banks, and the
  first steps (from a device he trusts, change the password, sign out
  other sessions, remove unknown app access and app passwords, check
  forwarding, filters, delegates and recovery details, tell his contacts).
  It has to be reachable without the account or phone that was lost, so a
  copy only in the mailbox, or only on the phone, does not count. None is
  optional hardening.
- **An independent copy.** For each provider that holds the only copy of
  something he could not afford to lose (mail, documents that exist only
  in the provider's own format, photos, the password vault), ask whether a
  copy exists outside that provider and how old it is. A closed, locked or
  taken account otherwise takes the data with it; the Mac's backup holds
  only what is stored on the Mac. None is Medium. A vault export is the
  hard case: it is every password in one file, and some managers' exports
  are not encrypted, so the copy belongs only on encrypted storage kept
  offline. The audit never makes, opens or asks to see an export.

## Severity guidance

- Critical: a forwarding address or filter Pablo does not recognize, an unknown
  signed-in device or app grant on a root account, a linked device on a
  messenger that Pablo does not recognize, or a stealer-log hit newer
  than the last password change for that account.
- High: a root account whose only second factor or recovery path is SMS, a
  compromised-website item for a root account that has not changed since the
  breach, an account Pablo did not open, the 1Password account password used
  elsewhere, a second-factor phone with no screen lock or past its last
  security update, a connection that can move money without needing to, an
  unrecognized or unneeded app with Accessibility, notification or SMS access
  on the second-factor phone, suspected stalkerware, a wallet seed in a
  synced file, email, chat, photo or note, or a wallet app from an
  unofficial source.
- Medium: a reused password shared with a root account, a breached non-root
  account with an unchanged password and no second factor, a money account
  without a second factor or with its alerts off or filtered away, root-account
  backup codes in a synced file, a free credit freeze left off, lock-screen
  notifications that show SMS codes, a pattern lock or theft protection off on
  the second-factor phone, or WhatsApp, Signal or Telegram without two-step
  verification or Registration Lock. Also: a root or money account shared
  outside a vault, a WhatsApp cloud backup without end-to-end encryption,
  Find Hub or Find My off on the second-factor phone, Play Protect off, a
  browser or messenger allowed to install apps, an unused connected app that
  can post or read messages, a sign-in provider with no second factor or only
  SMS, a public datum that a root-path provider accepts as proof of
  identity, or a wallet seed with a single copy or all copies in one place.
  From the checks added 2026-12-05: a delegation client or organization
  member Pablo does not recognize is Critical. A plaintext vault export in
  Downloads or a synced folder, a DNS record pointing at a service he
  closed, a mail domain within 60 days of expiry with auto-renew off, SMS
  as a money account's only factor where the carrier offers no lock, and a
  free carrier lock left off with SMS on a root or money account are High.
  A single hardware key with no spare, a passkey on one device with no
  second method, a browser holding root or money passwords beside the
  manager, a mail domain without auto-renew, transfer lock or an enforced
  DMARC policy, registrar contacts on the domain itself, an unclaimed
  account that pays out, a free identity or brokerage-transfer lock left
  off, no phone backup where the phone holds the only copy, app updates
  off on the phone, and no copy of irreplaceable data outside its provider
  are Medium.
- Low or optional hardening: breach data classes without credentials, weak
  passwords on throwaway accounts, a dormant low-value account left open, no
  SIM PIN, transfer limits or payment-app balances above need, no agreed way
  to verify money requests, Advanced Protection not enrolled, sensitive
  conversations in a messenger without end-to-end encryption, a profile
  findable by phone number, WhatsApp security notifications off or group adds
  open to everyone, a published address that also signs in to root accounts,
  other public personal data, a disused service holding a wallet's view key.

## Reference maintenance

Checked 2026-10-17; tiers, discovery, the second-factor phone, other account
tiers and carrier questions checked 2026-11-15. Money-account alerts, limits
and connections, backup-code storage, credit files and money-request
verification added 2026-11-15, informed by
[The Hackening](https://thehackening.vercel.app/#advice). Shared accounts,
sign-in addresses, messaging apps, social accounts and public exposure, and
the phone's encryption, finding, app-source, special-access and stalkerware
checks added 2026-11-23 from the Essential items of the
[Personal Security Checklist](https://digital-defense.io/); vendor pages
checked the same day. See [checklist coverage](checklist-coverage.md).
Self-custody wallets added 2026-12-04; wallet documentation checked the same day.
Added 2026-12-05 from [infosec.diy](https://infosec.diy/), vendor and
agency pages checked the same day: passwords kept in a browser beside the
manager and leftover exports, Gmail delegates and send-as, Apple security
keys and Sign in with Apple, the Microsoft account, deploy keys, hardware
keys and passkeys, money-account fallbacks, transfer locks and phone
verification, unclaimed accounts, identity locks, the further United States
agencies and carrier locks, Signal's number and timer settings, the phone's
app updates, security delay, backup and hardened mode, domains,
organizations administered alone, and losing an account. Not confirmed on a
vendor page: that Fidelity's lock stops transfers to another broker (its
public pages describe electronic withdrawals only), and Signal's support
pages, which refused automated reads (settings taken from Signal's blog).
See [checklist coverage](checklist-coverage.md).

- [Gmail delegation](https://support.google.com/mail/answer/138350)
- [Gmail "Send mail as"](https://support.google.com/mail/answer/22370)
- [Gmail POP](https://support.google.com/mail/answer/7104828)
- [Security keys for Apple Account](https://support.apple.com/en-us/102637)
- [Sign in with Apple](https://support.apple.com/en-us/102571)
- [Microsoft account sign-in methods](https://support.microsoft.com/en-ca/help/12428)
- [BitLocker recovery key](https://support.microsoft.com/en-us/windows/find-your-bitlocker-recovery-key-6b71ad27-0b89-ea08-f143-056f5ab347d6)
- [GitHub deploy keys](https://docs.github.com/en/authentication/connecting-to-github-with-ssh/managing-deploy-keys)
- [GitHub organization two-factor requirement](https://docs.github.com/en/organizations/keeping-your-organization-secure/managing-two-factor-authentication-for-your-organization/requiring-two-factor-authentication-in-your-organization)
- [GitHub OAuth app access restrictions](https://docs.github.com/en/organizations/managing-oauth-access-to-your-organizations-data/enabling-oauth-app-access-restrictions-for-your-organization)
- [YubiKey FIDO2 PIN](https://docs.yubico.com/software/yubikey/tools/authenticator/auth-guide/fido2.html)
- [Google passkeys and security keys](https://support.google.com/accounts/answer/13548313)
- [Apple passkey security](https://support.apple.com/en-us/102195)
- [Google Password Manager passkeys](https://developers.google.com/identity/passkeys/supported-environments)
- [Vanguard outgoing transfer lock](https://investor.vanguard.com/security-center)
- [Fidelity account protections](https://www.fidelity.com/security/overview)
- [Schwab verbal password](https://www.schwab.com/legal/public-security-tips)
- [SSA on creating your account](https://www.ssa.gov/pubs/EN-05-10220.pdf)
- [IRS Identity Protection PIN](https://www.irs.gov/identity-theft-fraud-scams/get-an-identity-protection-pin)
- [E-Verify Self Lock](https://www.e-verify.gov/faq/what-is-the-self-lock-feature)
- [FTC credit freezes and fraud alerts](https://consumer.ftc.gov/articles/credit-freezes-and-fraud-alerts)
- [Innovis freeze](https://www.innovis.com/personal/securityFreeze)
- [ChexSystems freeze](https://www.chexsystems.com/security-freeze/place-freeze)
- [NCTUE](https://www.nctue.com/consumers)
- [LexisNexis freeze](https://consumer.risk.lexisnexis.com/freeze)
- [Verizon SIM Protection](https://www.verizon.com/about/account-security/sim-swapping)
- [Verizon Number Lock](https://www.verizon.com/about/account-security/unauthorized-port-outs)
- [T-Mobile account fraud protections](https://www.t-mobile.com/support/plans-features/help-with-t-mobile-account-fraud)
- [AT&T Wireless Account Lock](https://www.att.com/support/article/wireless/000102016/)
- [FCC SIM-change rule, compliance date](https://www.govinfo.gov/content/pkg/FR-2026-11-17/html/2026-23400.htm)
- [Signal phone number privacy](https://signal.org/blog/phone-number-privacy-usernames/)
- [Signal linking-code phishing](https://cloud.google.com/blog/topics/threat-intelligence/russia-targeting-signal-messenger)
- [iPhone Stolen Device Protection](https://support.apple.com/en-us/120340)
- [iCloud Backup](https://support.apple.com/en-us/108366)
- [iPhone local backup encryption](https://support.apple.com/en-us/108353)
- [Android backup](https://support.google.com/android/answer/2819582)
- [Android version and Play system update](https://support.google.com/android/answer/7680439)
- [Play Store auto-update](https://support.google.com/googleplay/answer/113412)
- [Android Advanced Protection](https://support.google.com/android/answer/16339980)
- [ICANN EPP status codes](https://www.icann.org/resources/pages/epp-status-codes-2014-06-16-en)
- [ICANN on RDAP replacing WHOIS](https://www.icann.org/en/announcements/details/icann-update-launching-rdap-sunsetting-whois-27-01-2025-en)
- [SPF, RFC 7208](https://www.rfc-editor.org/rfc/rfc7208.txt)
- [DMARC, RFC 9989](https://www.rfc-editor.org/rfc/rfc9989.txt)
- [Google Workspace DKIM](https://knowledge.workspace.google.com/admin/security/set-up-dkim)
- [M3AAWG parked domains](https://www.m3aawg.org/sites/default/files/m3aawg_parked_domains_bcp-2022-06.pdf)
- [MTA-STS, RFC 8461](https://www.rfc-editor.org/rfc/rfc8461.txt)
- [Subdomain takeover](https://learn.microsoft.com/en-us/azure/security/fundamentals/subdomain-takeover)
- [Workspace administrator account practices](https://knowledge.workspace.google.com/admin/users/security-best-practices-for-administrator-accounts)
- [Workspace administrator recovery](https://knowledge.workspace.google.com/admin/users/recovering-administrator-access-to-your-account)
- [Workspace super admin self-recovery](https://knowledge.workspace.google.com/admin/users/allow-super-administrators-to-recover-their-password)
- [Workspace app access](https://knowledge.workspace.google.com/admin/apps/control-which-apps-access-google-workspace-data)
- [Workspace domain-wide delegation](https://knowledge.workspace.google.com/admin/apps/control-api-access-with-domain-wide-delegation)
- [Workspace system-defined rules](https://knowledge.workspace.google.com/admin/reports/view-and-edit-system-defined-rules)
- [Workspace Takeout](https://knowledge.workspace.google.com/admin/users/advanced/allow-or-block-google-takeout)

- [Have I Been Pwned API v3](https://haveibeenpwned.com/API/v3)
- [1Password Watchtower](https://support.1password.com/watchtower/)
- [Google Security Checkup](https://myaccount.google.com/security-checkup)
- [Gmail forwarding](https://support.google.com/mail/answer/10957)
- [Advanced Protection compatibility](https://support.google.com/accounts/answer/7539956)
- [Apple Account security](https://support.apple.com/en-us/102614)
- [GitHub account security](https://docs.github.com/en/authentication/keeping-your-account-and-data-secure)
- [1Password recovery codes](https://support.1password.com/recovery-codes/)
- [1Password Emergency Kit](https://support.1password.com/emergency-kit/)
- [1Password passkey unlock (beta)](https://support.1password.com/cs/passkeys/)
- [1Password PBKDF2](https://support.1password.com/pbkdf2/)
- [Android theft protection](https://support.google.com/android/answer/15146908)
- [Android screen lock advice](https://www.android.com/articles/how-to-secure-android-phone/)
- [Pixel lock-screen notifications](https://support.google.com/pixelphone/answer/16520562)
- [Google Authenticator sync](https://support.google.com/accounts/answer/1066447)
- [WhatsApp two-step verification](https://faq.whatsapp.com/general/26000021/)
- [Signal Registration Lock](https://support.signal.org/hc/en-us/articles/4850133017242)
- [FCC on SIM swapping](https://docs.fcc.gov/public/attachments/DOC-398483A1.txt)
- [WhatsApp linked devices](https://faq.whatsapp.com/378279804439436/?locale=en_US)
- [WhatsApp end-to-end encrypted backup](https://faq.whatsapp.com/490592613091019/?locale=en_US)
- [WhatsApp security notifications](https://faq.whatsapp.com/1524220618005378/?locale=en_US)
- [WhatsApp group privacy](https://faq.whatsapp.com/general/security-and-privacy/how-to-change-group-privacy-settings/?locale=en_US)
- [Signal linked devices](https://support.signal.org/hc/en-us/articles/360007320551-Linked-Devices)
- [Signal safety numbers](https://support.signal.org/hc/en-us/articles/360007060632-What-is-a-safety-number-and-why-do-I-see-that-it-changed)
- [Signal Secure Backups](https://support.signal.org/hc/en-us/articles/9708267671322-Signal-Secure-Backups)
- [Telegram FAQ](https://telegram.org/faq)
- [Google linked apps](https://support.google.com/accounts/answer/13533235)
- [X connected apps](https://help.x.com/en/managing-your-account/connect-or-revoke-access-to-third-party-apps)
- [Facebook apps and websites](https://www.facebook.com/help/170585223002660)
- [LinkedIn permitted services](https://www.linkedin.com/help/linkedin/answer/a519947)
- [Android encryption](https://source.android.com/docs/security/features/encryption)
- [Find Hub](https://support.google.com/android/answer/6160491)
- [Google Play Protect](https://support.google.com/googleplay/answer/2812853)
- [Android unknown apps](https://support.google.com/pixelphone/answer/7391672)
- [Android restricted settings](https://support.google.com/android/answer/12623953)
- [Android notification access](https://support.google.com/android/answer/15235441)
- [Android unused apps](https://support.google.com/android/answer/9431959)
- [Coalition Against Stalkerware](https://stopstalkerware.org/stalkerware-detection-removal-and-prevention/)
- [Apple Personal Safety User Guide](https://support.apple.com/guide/personal-safety/welcome/web)
- [BCRA Central de Deudores](https://www.bcra.gob.ar/situacion-crediticia/)
- [Nosis access right](https://www.nosis.com/es/legales/derecho-acceso)
- [Equifax Argentina (Veraz) privacy and access](https://www.soluciones.equifax.com.ar/legal/politica-privacidad/)
- [BCRA claims about financial products](https://www.bcra.gob.ar/reclamo-productos-servicios-financieros/)
- [ENACOM portability](https://www.enacom.gob.ar/portabilidad/)
- [ENACOM Res. 1391/2024, SIM changes](https://www.boletinoficial.gob.ar/detalleAviso/primera/319070/20241231)
- [ARCA Clave Fiscal levels](https://www.argentina.gob.ar/servicio/obtener-la-clave-fiscal)
