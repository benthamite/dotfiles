# Remediation pitfalls

Read before authorized remediation of an online account, a domain, a phone
or the router. Each entry is a step
whose side effect is easy to miss. Entries cite the vendor page that documents
them; an entry marked "observed" comes from a run and has no vendor page.
Before relying on an entry, check that the vendor's page still says it, and
add a pitfall met during remediation here with its source.

## Google

- **A password change revokes refresh tokens that carry Gmail scopes.** Before
  changing a Google account's password, list the local tools holding such a
  token for that account (`google-services.md`, "Auth", plus mail sync). After
  the change, re-grant each one with the command that section names and verify
  it with a real call. Tokens without Gmail scopes survive.
- **The 2-Step Verification phone and the recovery phone are separate
  settings.** Removing SMS from 2-Step Verification leaves the same number as
  the recovery phone, which can still reset the account. Remove or replace it
  in both places, and check the account's other phone numbers too: Google says
  a deleted recovery number may still be used by other Google services.
- **A new session can be locked out of security changes.** After a sign-in
  Google does not trust, "couldn't verify it's you" can block both the
  password change page and turning on 2-Step Verification, even in the
  owner's usual browser. The account-recovery flow, with the code sent to the
  recovery email, may still allow the password change. If 2-Step Verification
  has to wait for the lock to lift, give that wait its own TODO.

- **Backup codes cannot be downloaded under the Advanced Protection
  Program.** The way back in is a second passkey or key, or a recovery
  request that Google says takes a few days. Register the spare before
  enrolling.
- **Deleting a Workspace domain-wide delegation client stops every app that
  relies on it at once.** Find out who uses each client before deleting
  one. Adding or editing a client can take 24 hours to apply; deleting does
  not wait.

## Apple

- **Setting a recovery key turns off Apple's standard account recovery.**
  Without the key, and a trusted device or number, the account is lost for
  good. A recovery contact does not have this effect.
- **Security keys for the Apple Account come in pairs.** Apple requires at
  least two. Losing every key and every trusted device locks the account
  permanently, and a device too old to support security keys can no longer
  sign in.
- **Advanced Data Protection turns off access to the data at iCloud.com**
  until it is allowed again from a trusted device, and each web session is
  then approved there. Every device signed in to the account must run
  software that supports it, or be removed from the account first. It needs
  a recovery contact or recovery key: see the first entry before choosing
  the key.

## Phone and hardware keys

- **Never guess a SIM PIN.** A SIM that has never had one uses the
  carrier's default. Look it up on the carrier's page before turning the
  PIN on. Wrong guesses lock the SIM until the carrier supplies a PUK, and
  wrong PUK entries make it unusable.
- **Eight wrong PIN entries block a YubiKey's FIDO2 function.** The only
  way out is a reset, which deletes every passkey and registration on the
  key. After three wrong entries in a row the key must be reinserted. Other
  makers set their own limits: check before trying a half-remembered PIN.
- **A carrier lock has to come off for a SIM, eSIM or phone change, or a
  port, and does not come back by itself.** Turn it on again after.
  Verizon's SIM Protection takes 15 minutes to release.

## Domains and mail

- **A domain may have only one SPF record.** Two give a permanent error,
  so SPF fails for all mail. Add a sender to the existing record. A record
  may cause at most ten DNS lookups (`include`, `a`, `mx`, `exists`,
  `redirect`), nested ones counted.
- **A DMARC policy on the main domain applies to every subdomain** that has
  no record of its own, unless the record carries an `sp=` tag. Before
  moving to `reject`, find the subdomains that send mail (a newsletter or
  billing service often uses one) and read the aggregate reports first.
- **Changing DNS host with DNSSEC on breaks the domain** unless the DS
  record is removed at the registrar first and its TTL has run out, or the
  two hosts support a migration that keeps signing. Resolvers that validate
  otherwise return errors for every name under the domain.
- **A CAA record forbids every certificate authority it does not name.**
  List each authority already issuing for the domain, hosting providers'
  included, before publishing one; an omitted authority's next renewal
  fails.

## Router

- **Turning UPnP off can break what relied on it:** multiplayer games,
  peer-to-peer connections, and some calling and remote-assistance apps.
  Say so beforehand, and add a port forward for the one that matters
  instead of turning UPnP back on.

## 1Password

- **A password change does not create new encryption keys or change the
  Secret Key.** It re-wraps the existing keys under the new password.
  Regenerating the Secret Key is a separate action, and each signed-in device
  then asks for it. If the account password and Secret Key may both have
  leaked, change both.
- **After changing the password or Secret Key, make a new Emergency Kit** and
  destroy the old copies, including any with the old password written in.
- **The key derivation is not configurable.** 1Password fixes the PBKDF2
  iteration count; an older account moves to the current count only when its
  password or Secret Key changes. There is nothing to tune.

## Bitwarden

- **Changing the main password does not replace the encryption key** unless
  "Also rotate my account's encryption key" is ticked. Rotating it requires
  signing out of every app first: a session still using the old key
  corrupts data beyond recovery. Make a password-protected export before,
  with the owner; an account-restricted export cannot be imported after.
- **The two-step recovery code turns off every two-step method**, and a new
  code replaces it after use. Adding a method or changing the main password
  does not change the code.
- **Raising the key-derivation setting does not rotate the key** either; it
  re-wraps it.

## Amazon

- **Amazon's passwordless sign-in sends a one-time code by SMS, WhatsApp or
  email.** An account with no password is only as safe as that number or
  mailbox. Adding a passkey keeps the password usable, and Amazon allows one
  passkey per passkey provider. Delete a passkey from both Amazon and the
  password manager.

## AWS

- **After adding MFA to the root user, sign out and back in** (observed in a
  friend's run, 2026-11-07; not in AWS's documentation). The console showed
  "You need permissions" until a fresh sign-in. AWS documents the same step
  for IAM users whose policies require MFA: a session started without MFA
  does not carry it.

## Sources

Checked 2026-11-15.

- [Google OAuth refresh token expiration](https://developers.google.com/identity/protocols/oauth2#expiration)
- [Google recovery phone](https://support.google.com/accounts/answer/183723)
- [Google account phone numbers](https://support.google.com/accounts/answer/3463280)
- [1Password change account password](https://support.1password.com/change-account-password/)
- [1Password Emergency Kit](https://support.1password.com/emergency-kit/)
- [1Password PBKDF2](https://support.1password.com/pbkdf2/)
- [Bitwarden account encryption key](https://bitwarden.com/help/account-encryption-key/) (checked 2026-11-26)
- [Bitwarden two-step recovery code](https://bitwarden.com/help/two-step-recovery-code/) (checked 2026-11-26)
- [1Password security white paper](https://1passwordstatic.com/files/security/1password-white-paper.pdf), §A.5
- [Amazon sign-in without a password](https://www.amazon.com/gp/help/customer/display.html?nodeId=TQ2Hs0FBkC4Y6eaL7A)
- [Amazon passkeys](https://www.amazon.com/gp/help/customer/display.html?nodeId=TPphmhSWBgcI9Ak87p)
- [AWS IAM self-managed MFA tutorial](https://docs.aws.amazon.com/IAM/latest/UserGuide/tutorial_users-self-manage-mfa-and-creds.html)

Checked 2026-12-05, for the entries first listed on
[infosec.diy](https://infosec.diy/). Neither Apple nor Google states how
many wrong SIM PIN entries lock a SIM, so the entry gives no number.

- [Google backup codes](https://support.google.com/accounts/answer/1187538)
- [Advanced Protection recovery](https://support.google.com/accounts/answer/7539956)
- [Workspace domain-wide delegation](https://knowledge.workspace.google.com/admin/apps/control-api-access-with-domain-wide-delegation)
- [Apple recovery key](https://support.apple.com/en-us/109345)
- [Security keys for Apple Account](https://support.apple.com/en-us/102637)
- [Advanced Data Protection](https://support.apple.com/en-us/108756)
- [iCloud data on the web](https://support.apple.com/en-us/102630)
- [iPhone SIM PIN](https://support.apple.com/en-us/118228)
- [YubiKey FIDO2 PIN](https://docs.yubico.com/software/yubikey/tools/authenticator/auth-guide/fido2.html)
- [Verizon SIM Protection](https://www.verizon.com/about/account-security/sim-swapping)
- [SPF, RFC 7208](https://www.rfc-editor.org/rfc/rfc7208.txt), sections 3.2 and 4.6.4
- [DMARC, RFC 9989](https://www.rfc-editor.org/rfc/rfc9989.txt), section 4.7
- [Cloudflare on DNSSEC and changing nameservers](https://developers.cloudflare.com/dns/dnssec/)
- [CAA, RFC 8659](https://www.rfc-editor.org/rfc/rfc8659.txt), section 3
- [Let's Encrypt on CAA](https://letsencrypt.org/docs/caa/)
- [Netgear on UPnP](https://kb.netgear.com/24306/How-do-I-enable-Universal-Plug-and-Play-on-my-Nighthawk-router)
