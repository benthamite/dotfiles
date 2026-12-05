# Checklist coverage

Maintenance aid, not a run-time reference. Read it when the
[Personal Security Checklist](https://digital-defense.io/) or
[infosec.diy](https://infosec.diy/) changes, or before moving or removing a
check either supplied. It maps each item the checklist marks Essential, and
each infosec.diy step (last section), to the place that carries it.

Source: `personal-security-checklist.yml` in
`Lissy93/personal-security-checklist`, last changed 2026-10-29, read
2026-11-23: 94 Essential items of 258. To update, list the Essential items of
the current file, compare their titles with the tables below, and place each
new one by these rules.

- **check**: a state the audit reads or asks about, which can be a finding.
- **hardening**: recorded and reported as optional hardening, never with a
  severity. Used for items that only limit tracking.
- **interview**: a practice no setting records, asked in
  [habits](habits.md).
- **narrowed**: the checklist's wording does not fit Pablo's situation or
  contradicts a vendor's guidance, so a narrower check carries it. The
  reference named gives the reason. Do not widen one without his decision.

## Authentication

| Item | Carried by | As |
|---|---|---|
| Use a Strong Password | accounts: Vault hygiene; machine: Unlock | check |
| Don't Reuse Passwords | accounts: Vault hygiene, Root-account controls | check |
| Use a Secure Password Manager | accounts: Vault hygiene, Account discovery | check |
| Avoid Sharing Passwords | accounts: Vault hygiene; habits: Sharing and posting | check, interview |
| Enable 2-Factor Authentication | accounts: Root-account controls, Money, identity and communication accounts | check |
| Keep Backup Codes Safe | accounts: Reset graph | check |

## Web browsing

| Item | Carried by | As |
|---|---|---|
| Block Ads | machine: Browsers, Content blocker | check |
| Ensure Website is Legitimate | habits: Links, sign-ins and prompts | interview |
| Watch out for Browser Malware | machine: Browsers, Safe Browsing; extension inventory; habits: Pop-ups | check, interview |
| Use a Privacy-Respecting Browser | machine: Browsers, Browser, search engine and fingerprint | hardening, narrowed |
| Use a Private Search Engine | machine: Browsers, Browser, search engine and fingerprint | hardening |
| Remove Unnecessary Browser Addons | machine: Privileged applications, extension inventory | check |
| Keep Browser Up-to-date | machine: Browsers, Version | check |
| Check for HTTPS | machine: Browsers, HTTPS; habits: Where sign-ins start | check, interview |
| Use DNS-over-HTTPS | machine: Browsers, Secure DNS | hardening |
| Compartmentalise Your Browsing | machine: Actual isolation (profiles) | check |
| Use Incognito | habits: Someone else's computer | interview |
| Understand Your Browser Fingerprint | machine: Browsers, Browser, search engine and fingerprint | hardening, narrowed |
| Manage Cookies | machine: Browsers, Cookies and sessions | narrowed |
| Block Third-Party Cookies | machine: Browsers, Third-party cookies | hardening |
| Block Third-Party Trackers | machine: Browsers, Content blocker | hardening |

## Email

| Item | Carried by | As |
|---|---|---|
| Have more than one email address | accounts: Reset graph, sign-in addresses | hardening |
| Keep Email Address Private | accounts: Reset graph, sign-in addresses | hardening, narrowed |
| Keep your Account Secure | accounts: Root-account controls | check |
| Disable Automatic Loading of Remote Content | machine: Browsers, Remote content in mail | check |

## Messaging

| Item | Carried by | As |
|---|---|---|
| Only Use Fully End-to-End Encrypted Messengers | accounts: Messaging apps, Encryption | check |
| Use only Open Source Messaging Platforms | accounts: Messaging apps, Encryption | hardening, narrowed |
| Use a "Trustworthy" Messaging Platform | accounts: Messaging apps, Encryption | hardening, narrowed |
| Check Security Settings | accounts: Messaging apps, Security notifications, Group adds, Presence | check |
| Ensure your Recipients Environment is Secure | habits: Messages | interview |
| Disable Cloud Services | accounts: Messaging apps, Linked devices, Backups | check, narrowed |
| Secure Group Chats | accounts: Messaging apps, Group adds; habits: Messages | check, interview |
| Create a Safe Environment for Communication | accounts: Messaging apps; habits: Messages | check, interview |

## Social media

| Item | Carried by | As |
|---|---|---|
| Secure your Account | accounts: Money, identity and communication accounts | check |
| Check Privacy Settings | accounts: Social accounts, Audience settings | check |
| Think of All Interactions as Public | habits: Sharing and posting | interview |
| Think of All Interactions as Permanent | habits: Sharing and posting | interview |
| Don't Reveal too Much | accounts: Social accounts, Public data; habits: Sharing and posting | check, interview |
| Be Careful what you Upload | habits: Sharing and posting | interview |
| Don't Share Email or Phone Number | accounts: Social accounts, Audience settings, Public data | check |
| Don't Grant Unnecessary Permissions | accounts: The second-factor phone, Special access | check |
| Be Careful of 3rd-Party Integrations | accounts: Social accounts, Connected apps, Sign in with another account | check, narrowed |
| Avoid Publishing Geo Data while still Onsite | habits: Sharing and posting | interview |

## Networks

| Item | Carried by | As |
|---|---|---|
| Use a VPN | machine: Untrusted networks | hardening, narrowed |
| Change your Router Password | machine: Other devices on Pablo's network | check |
| Use WPA2, and a strong password | machine: Wi-Fi | check |
| Keep router firmware up-to-date | machine: Other devices on Pablo's network | check |

## Mobile devices

| Item | Carried by | As |
|---|---|---|
| Encrypt your Device | accounts: The second-factor phone, Encryption | check |
| Turn off connectivity features that aren't being used | habits: Radios | interview |
| Keep app count to a minimum | accounts: The second-factor phone, App count | check |
| App Permissions | accounts: The second-factor phone, Special access | check |
| Only install Apps from official source | accounts: The second-factor phone, App sources | check, narrowed |
| Set up a mobile carrier PIN | accounts: Phone-number exposure | check, narrowed |

## Personal computers

| Item | Carried by | As |
|---|---|---|
| Keep your System up-to-date | machine: Platform controls | check |
| Encrypt your Device | machine: Platform controls (FileVault) | check |
| Backup Important Data | machine: Authentication and recovery | check |
| Be Careful Plugging USB Devices into your Computer | machine: Platform controls, Accessories; habits: Unknown USB devices | check, interview |
| Activate Screen-Lock when Idle | machine: Platform controls, Lock when idle | check |
| Disable Cortana or Siri | machine: Platform controls, Voice assistants and dictation | check, narrowed |
| Review your Installed Apps | machine: Privileged applications, installed apps | check |
| Manage Permissions | machine: Privileged applications, privacy grants | check |
| Disallow Usage Data from being sent to the Cloud | machine: Platform controls, Analytics | hardening |
| Avoid Quick Unlock | machine: Platform controls, Unlock | check, narrowed |
| Power Off Computer, instead of Standby | machine: Platform controls, Sleep; habits: Travel | narrowed, interview |

## Smart home

| Item | Carried by | As |
|---|---|---|
| Rename devices to not specify brand/model | machine: Other devices on Pablo's network | hardening |
| Disable microphone and camera when not in use | machine: Other devices on Pablo's network; habits: Camera and microphone | check, interview |
| Understand what data is collected, stored and transmitted | machine: Other devices on Pablo's network | hardening |
| Set privacy settings, and opt out of sharing data with third parties | machine: Other devices on Pablo's network | hardening |
| Don't link your smart home devices to your real identity | machine: Other devices on Pablo's network (vendor account) | narrowed |
| Keep firmware up-to-date | machine: Other devices on Pablo's network | check |
| Protect your Network | machine: Wi-Fi | check |

## Personal finance

| Item | Carried by | As |
|---|---|---|
| Sign up for Fraud Alerts and Credit Monitoring | accounts: Account discovery, Credit files | check |
| Apply a Credit Freeze | accounts: Credit files | check, narrowed |

## Human aspect

| Item | Carried by | As |
|---|---|---|
| Verify Recipients | habits: Requests for money, codes or changed payment details | interview |
| Don't Trust Your Popup Notifications | habits: Pop-ups and browser warnings | interview |
| Never Leave Device Unattended | machine: Lock when idle, Find My Mac; accounts: Finding and erasing; habits: Stepping away | check, interview |
| Prevent Camfecting | machine: Privileged applications, privacy grants; habits: Camera and microphone | check, narrowed |
| Stay protected from shoulder surfers | habits: Screens in public | interview |
| Educate yourself about phishing attacks | habits: Links, sign-ins and prompts | interview |
| Watch out for Stalkerware | accounts: The second-factor phone, Stalkerware; machine: Configuration profiles, privacy grants | check |
| Install Reputable Software from Trusted Sources | supply chain; machine: Platform controls (Gatekeeper); accounts: App sources | check |
| Store personal data securely | machine: Authentication and recovery, where personal documents live | check |
| Obscure Personal Details from Documents | habits: Identity documents sent to third parties | interview |
| Do not assume a site is secure, just because it is `HTTPS` | habits: Where sign-ins start | interview |

## Physical security

| Item | Carried by | As |
|---|---|---|
| Destroy Sensitive Documents | habits: Paper and records | interview |
| Opt-Out of Public Records | accounts: Social accounts, People-search listings; habits: Paper and records | check, interview |
| Watermark Documents | habits: Identity documents sent to third parties | interview |
| Don't Reveal Info on Inbound Calls | habits: Calls | interview |
| Stay Alert | habits: New surroundings | interview |
| Secure Perimeter | habits: The home | interview |
| Physically Secure Devices | habits: Stepping away, Screens in public | interview |
| Keep Devices Out of Direct Sight | habits: Devices out of sight | interview |
| Protect your PIN | habits: Entering a PIN | interview |
| Check for Skimmers | habits: Entering a PIN | interview |

## Narrowed items

Each is a decision about how far the checklist's advice applies. The reason
sits beside the check.

| Checklist advice | What the audit does instead |
|---|---|
| Use only open-source, "trustworthy" messengers | Records which are; reports only missing end-to-end encryption |
| Avoid desktop and web messaging companions | Audits linked devices and local archives |
| Avoid social sign-in | Adds the edge to the reset graph; reports a weak provider account |
| Use a paid VPN | Asks about untrusted networks; none is optional hardening |
| Install apps only from the official store | Records a store Pablo chose; reports other install channels |
| Set a carrier PIN | Checks what the carrier offers; Argentina's carriers offer none |
| Apply a credit freeze | Checks what each country offers; Argentina has none |
| Use a password instead of biometrics | Checks the password behind Touch ID |
| Shut down instead of sleeping | Travel practice only |
| Disable Siri | Checks Siri while locked and where audio goes |
| Use a privacy browser; reduce the fingerprint | Records the browser; no gap reported |
| Clear cookies regularly | Not recommended; checks sessions and profiles |
| Keep the email address private | Checks whether a published address signs in to root accounts |
| Cover the webcam | Not recommended on a MacBook, per Apple |
| Keep smart-home accounts anonymous | Checks the vendor account's second factor |

## infosec.diy

Second mapped source: [infosec.diy](https://infosec.diy/), a step-by-step
setup guide. Its steps are embedded in the page's script, which no fetch
tool renders: download the page and read the `SESSION({...})` blocks as
text, never running its script. Read 2026-12-05: 105 steps in 11 sessions,
plus six repeating upkeep items, every step dated 2026-11 by the site. To
update, list the current steps by number and title, compare with the table
below, and place each new one by the rules at the top of this file. The
site is a guide to setting things up; the audit checks the resulting state
and leaves the setting up to remediation.

| Step | Carried by | As |
|---|---|---|
| 0.1 Install a password manager | accounts: Vault hygiene | check |
| 0.2 Save your recovery info offline | accounts: Root-account controls (Emergency Kit, recovery code, the manager's own authenticator), Reset graph (backup codes) | check |
| 0.3 Set new passwords on important accounts | accounts: Vault hygiene, Root-account controls | check |
| 0.4 Import browser passwords, turn off browser saving | accounts: Vault hygiene (a second store, leftover exports) | check |
| 1.1 Lock your mobile number | accounts: Phone-number exposure | check |
| 1.2 Freeze your credit at the four main bureaus | accounts: Credit files | check |
| 1.3 Get an IRS PIN | accounts: Locks against identity misuse | check |
| 1.4 Lock investment accounts against transfers | accounts: Money (transfer lock) | check |
| 1.5 Replace SMS 2FA on bank and brokerage accounts | accounts: Money (method behind the second factor) | check |
| 1.6 Set a verbal password | accounts: Money (what a caller must give) | hardening |
| 1.7 Create your "my Social Security" account | accounts: Accounts not yet claimed | check |
| 1.8 Create logins for every retirement account | accounts: Accounts not yet claimed | check |
| 1.9 Turn on E-Verify Self Lock | accounts: Locks against identity misuse | check |
| 1.10 Agree on a family code word | accounts: Communication | hardening |
| 2.1 Run Google Security Checkup | accounts: Root-account controls, Google | check |
| 2.2 Turn on Advanced Data Protection | machine: Authentication and recovery | hardening |
| 2.3 2FA and a passkey on GitHub | accounts: Root-account controls, GitHub | check |
| 2.4 Add a passkey to your Microsoft account | accounts: Root-account controls, Microsoft account | check |
| 2.5 Clean up the Apple Account | accounts: Root-account controls, Apple Account | check |
| 2.6 Check Gmail forwarding, filters and delegates | accounts: Root-account controls, Google | check |
| 2.7 Save an "if I'm hacked" plan | accounts: Losing an account | hardening |
| 2.8, 3.18 Use an AI assistant to audit | this skill | n/a |
| 3.1 Automatic updates on the phone | accounts: The second-factor phone, Updates, App and system-component updates | check |
| 3.2 Set a SIM PIN | accounts: The second-factor phone, SIM PIN | hardening |
| 3.3 Turn on phone theft protection | accounts: The second-factor phone, Theft protection, Security delay | check, hardening |
| 3.4 Turn on laptop disk encryption | machine: Platform controls (FileVault, FileVault recovery), other computers | check |
| 3.5 Automatic updates on the laptop | machine: Platform controls | check |
| 3.6 Turn on the laptop's firewall | machine: Platform controls | check |
| 3.7 Require a password right after sleep | machine: Platform controls, Lock when idle | check |
| 3.8 Device finding on the laptop | machine: Platform controls, Find My Mac | check |
| 3.9 Back up phone and laptop | accounts: The second-factor phone, Backup; machine: Authentication and recovery | check |
| 3.10 Lock down Signal | accounts: Communication, Messaging apps; habits: Linking codes | check, hardening, interview |
| 3.11 WhatsApp two-step verification | accounts: Communication | check |
| 3.12 Secure your browser | machine: Browsers and mail clients; accounts: The second-factor phone, Browser | check |
| 3.13 DNS filtering with Quad9 or NextDNS | machine: DNS filtering | hardening |
| 3.14 Hide lock-screen notification content | accounts: The second-factor phone, Lock-screen notifications | check |
| 3.15 Separate work and personal browser profiles | machine: Actual isolation | check |
| 3.16 Device finding on the phone | accounts: The second-factor phone, Finding and erasing | check |
| 3.17 Sign up for a data broker removal service | accounts: People-search listings; habits: Paper and records | check, narrowed |
| 4.1 Buy two physical security keys | machine: Authentication and recovery; accounts: Hardware security keys and passkeys | hardening, narrowed |
| 4.2 Set a PIN on each key | accounts: Hardware security keys and passkeys, A PIN on each key | hardening |
| 4.3 Add both keys to important accounts | accounts: Hardware security keys and passkeys, A spare | check |
| 4.4 Add passkeys to important accounts | accounts: Root-account controls; Where passkeys live | check |
| 4.5 Make keys the only 2FA on brokerage accounts | accounts: Money (method behind the second factor) | check |
| 4.6 Store a third key outside your home | accounts: Hardware security keys and passkeys, Where the keys are | hardening |
| 5.1 Replace a router that no longer gets updates | machine: Other devices on Pablo's network | check |
| 5.2 Secure the router admin login | machine: Other devices on Pablo's network (admin password, cloud account) | check |
| 5.3 Update router firmware, automatic updates | machine: Other devices on Pablo's network | check |
| 5.4 Turn off remote administration, WPS and UPnP | machine: Other devices on Pablo's network; Wi-Fi, WPS | check |
| 5.5 Split main and guest networks | machine: Wi-Fi, Separation | hardening |
| 5.6 Set Quad9 or NextDNS on the router | machine: DNS filtering | hardening |
| 5.7 Install Mullvad VPN for untrusted networks | machine: Untrusted networks | hardening, narrowed |
| 6.1 Separate admin accounts, at least two | accounts: Organizations administered alone, The admin account | hardening, narrowed |
| 6.3 Confirm super admin recovery info | accounts: Organizations administered alone, The way back in | check |
| 6.5 Break-glass emergency admin account | accounts: Organizations administered alone, The way back in | narrowed |
| 6.9 Third-party app access and domain-wide delegation | accounts: Organizations administered alone, Apps and delegation | check |
| 6.10 Admin alert rules | accounts: Organizations administered alone, Alerts | check |
| 6.11 Drive external sharing defaults | accounts: Organizations administered alone, Sharing and export | hardening |
| 6.15 Google Takeout policy | accounts: Organizations administered alone, Sharing and export | hardening |
| 7.1 Secure the registrar account | accounts: Reset graph and root accounts | check |
| 7.3 Registrar lock for every domain | accounts: Domains Pablo owns, Transfer lock | check |
| 7.4 Auto-renew and current payment method | accounts: Domains Pablo owns, Renewal | check |
| 7.5 Registrar contact email off the domain | accounts: Domains Pablo owns, Contact addresses | check |
| 7.6 SPF, DKIM and DMARC | accounts: Domains Pablo owns, Mail authentication | check |
| 7.7 Protect domains that don't send email | accounts: Domains Pablo owns, Domains that send no mail | check |
| 7.8 DNSSEC | accounts: Domains Pablo owns, DNSSEC, CAA and MTA-STS | hardening |
| 7.9 Remove stale DNS records | accounts: Domains Pablo owns, Stale records | check |
| 7.10 Tighten DMARC to quarantine, then reject | accounts: Domains Pablo owns, Mail authentication; remediation | check |
| 7.11 WHOIS privacy | accounts: Social accounts, Domain registration records | check |
| 7.12 MTA-STS and TLS reporting | accounts: Domains Pablo owns, DNSSEC, CAA and MTA-STS | hardening |
| 7.13 CAA records | accounts: Domains Pablo owns, DNSSEC, CAA and MTA-STS | hardening |
| 8.3 SSO and sharing in other tools (GitHub part) | accounts: Organizations administered alone, GitHub organizations | check |
| 9.2, 9.3 Export Workspace, other tools and the vault | accounts: Losing an account, An independent copy | check |
| 9.4 One drive on-site, one off-site | machine: Authentication and recovery (off-site copy) | check |
| 10.1 Lockdown Mode or Advanced Protection on devices | machine: Platform controls; accounts: The second-factor phone, Hardened mode | hardening |
| 10.2 Advanced Protection for the Google account | accounts: Root-account controls, Google | hardening |
| 10.3 Prepare devices for border crossings | habits: Travel, What crosses a border | interview |
| 10.4 to 10.7 Secure-comms phone, travel laptop and phone, separate manager account | habits: Devices for high-risk travel and sensitive contacts | interview |
| Upkeep: this year's IRS PIN | accounts: Locks against identity misuse | check |
| Upkeep: test the backup key | accounts: Hardware security keys and passkeys, The spare works | check |
| Upkeep: review recovery info | SKILL.md: quarterly accounts check | check |
| Upkeep: recheck people-search sites | accounts: People-search listings | check |
| Upkeep: refresh the offline backup, test a restore | machine: Authentication and recovery | check |

Not carried, by the rule in [accounts](accounts.md) that an organization
with other administrators or staff is out of scope: 6.2 (beyond the
administrator's own second factor), 6.4, 6.6 to 6.8, 6.12 to 6.14, 7.2,
8.1, 8.2, the rest of 8.3, 8.4 to 8.6, 9.1, 9.5 to 9.7, and the upkeep item
on admin roles and login logs. Widening this needs Pablo's decision (he
chose the sole-administrator subset on 2026-12-05).

Narrowed, with the reason beside each check:

| Site advice | What the audit does instead |
|---|---|
| Buy two security keys | Having none is optional hardening; keys he has are checked for a spare |
| Keep at least two super admins and a break-glass account | For a sole administrator, checks the recovery path and keeps self-recovery on, as Google advises |
| Sign up for a data broker removal service | Records listings; removal is remediation |
| Install Mullvad; use Quad9 or NextDNS | Names no product as required; records what is in use |
