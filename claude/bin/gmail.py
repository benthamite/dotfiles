#!/usr/bin/env python3
"""gmail.py — thin Gmail API wrapper for Google Workspace accounts.

Replaces the gmail_* tools from the (former) google-workspace-epoch MCP
server. Auth is shared with sheets.py via _gworkspace_auth.py and uses the
GOOGLE_WORKSPACE_* env vars; see that module for the per-account env-var
mapping.

Pass --account {epoch,personal,baish,email-triage} on any subcommand. Default is `personal`, as in gdoc.

Usage:
  gmail.py [--account epoch|personal|baish|email-triage] query <gmail-search-query> [--max=N]
      Search Gmail. Returns one line per match: <id>\\t<from>\\t<date>\\t<subject>.
  gmail.py [--account ...] whoami
      Print the authenticated Gmail mailbox email.
  gmail.py [--account ...] get <message-id> [--format=full|metadata|raw]
      Fetch a message. Default format=full prints headers + plaintext body
      (or HTML stripped to text if no plaintext part exists).
  gmail.py [--account ...] raw <message-id>
      Print the raw Gmail API JSON for a message (debugging / unusual fields).
  gmail.py [--account ...] attachment <message-id> <attachment-id> <output-path>
      Download an attachment to <output-path>.
  gmail.py [--account ...] archive <message-id>
      Remove the INBOX label from a message.
  gmail.py [--account ...] draft --to=<addr> [--subject=<s>] [--reply-to=<message-id>] [--body=<text> | --body-file=<path>] [--cc=<addr>] [--bcc=<addr>] [--attach=<path> ...] [--markdown]
      Create a draft. Prints the new draft ID on stdout. With --reply-to the
      draft lands in that message's thread (In-Reply-To and References set,
      subject defaults to "Re: <parent subject>"). --reply-account=<acct> reads the
      parent from another of the mailboxes (threading headers only).
  gmail.py [--account ...] send --to=<addr> [--subject=<s>] [--reply-to=<message-id>] [--body=<text> | --body-file=<path>] [--cc=<addr>] [--bcc=<addr>] [--attach=<path> ...] [--markdown]
      Send an email. Prints the sent message ID. --reply-to works as for draft.
  gmail.py [--account ...] reply <message-id> [--to=<addr>] [--body=<text> | --body-file=<path>] [--attach=<path> ...] [--markdown]
      Reply to a thread (preserves In-Reply-To and References).
  --markdown (draft, send, reply) renders the body as GitHub-flavoured
      Markdown in the HTML part, line breaks kept; the plain part keeps the
      source. Every automated email to Pablo uses it (service-access.md).
  gmail.py [--account ...] send-draft <draft-id>
      Send a previously created draft.
  gmail.py [--account ...] delete-draft <draft-id>
      Delete a draft without sending it.
"""

import argparse
import base64
import email.message
import json
import mimetypes
import os
import sys
import urllib.parse

sys.dont_write_bytecode = True  # keep __pycache__ out of the Drive-synced tree

sys.path.insert(0, os.path.dirname(__file__))
from _gworkspace_auth import api_request, preflight  # noqa: E402
from _mail_body import set_body  # noqa: E402

API = "https://gmail.googleapis.com/gmail/v1/users/me"
ACCOUNTS = ["epoch", "personal", "baish", "email-triage"]


def _decode_body(payload):
    """Pull a plaintext body out of a Gmail message payload, falling back to HTML."""

    def find(parts, mime):
        for p in parts:
            if p.get("mimeType") == mime and p.get("body", {}).get("data"):
                return p["body"]["data"]
            if "parts" in p:
                hit = find(p["parts"], mime)
                if hit:
                    return hit
        return None

    parts = [payload] if "parts" not in payload else payload["parts"]
    data = find(parts, "text/plain") or find(parts, "text/html")
    if not data and payload.get("body", {}).get("data"):
        data = payload["body"]["data"]
    if not data:
        return ""
    return base64.urlsafe_b64decode(data + "=" * (-len(data) % 4)).decode(
        "utf-8", errors="replace"
    )


def _headers(msg):
    return {h["name"].lower(): h["value"] for h in msg.get("payload", {}).get("headers", [])}


def _list_attachments(payload):
    out = []
    parts = [payload] if "parts" not in payload else payload["parts"]
    stack = list(parts)
    while stack:
        p = stack.pop()
        if "parts" in p:
            stack.extend(p["parts"])
            continue
        body = p.get("body", {})
        if body.get("attachmentId"):
            out.append(
                {
                    "filename": p.get("filename", ""),
                    "mimeType": p.get("mimeType", ""),
                    "size": body.get("size", 0),
                    "attachmentId": body["attachmentId"],
                }
            )
    return out


def _print_yaml(d):
    for k, v in d.items():
        print(f"{k}: {v}")


def _qs(v):
    return urllib.parse.quote(str(v), safe="")


def _read_body(args):
    if args.body_file:
        with open(args.body_file) as f:
            return f.read()
    return args.body or ""


def _add_attachments(msg, paths):
    for path in paths or []:
        mime_type, _ = mimetypes.guess_type(path)
        if mime_type:
            maintype, subtype = mime_type.split("/", 1)
        else:
            maintype, subtype = "application", "octet-stream"
        with open(path, "rb") as f:
            msg.add_attachment(
                f.read(),
                maintype=maintype,
                subtype=subtype,
                filename=os.path.basename(path),
            )


def _reply_context(message_id, account):
    """Return (threadId, headers) of the message a reply should attach to."""
    parent = api_request(
        "GET",
        f"{API}/messages/{message_id}?format=metadata&metadataHeaders=From&metadataHeaders=Subject&metadataHeaders=Message-ID&metadataHeaders=References",
        account=account,
    )
    return parent.get("threadId"), _headers(parent)


def _set_reply_headers(msg, parent_headers):
    """Add the threading headers that make `msg` a reply to `parent_headers`."""
    if "message-id" in parent_headers:
        msg["In-Reply-To"] = parent_headers["message-id"]
        msg["References"] = (
            parent_headers.get("references", "") + " " + parent_headers["message-id"]
        ).strip()


def _reply_subject(parent_headers):
    subject = parent_headers.get("subject", "")
    if not subject.lower().startswith("re:"):
        subject = "Re: " + subject
    return subject


def _build_message(args):
    """Build the outgoing message for draft/send.

    Returns (raw, threadId); threadId is None unless --reply-to was given.
    """
    thread_id = None
    parent_headers = None
    reply_account = getattr(args, "reply_account", None)
    if reply_account and not getattr(args, "reply_to", None):
        sys.exit("ERROR: --reply-account needs --reply-to")
    if getattr(args, "reply_to", None):
        thread_id, parent_headers = _reply_context(
            args.reply_to, reply_account or args.account)
        if reply_account and reply_account != args.account:
            # The thread ID belongs to the other mailbox; the threading
            # headers alone put the reply in the recipients' thread.
            thread_id = None
    subject = args.subject
    if (parent_headers is None and subject is not None
            and subject.strip().lower().startswith(("re:", "fwd:", "fw:"))):
        # 2026-11-04: a "Re:" message sent as a new email, because the thread
        # was in another account, reached everyone as a separate thread.
        sys.exit("ERROR: a 'Re:'/'Fwd:' subject without --reply-to is a fake "
                 "reply that recipients see as a new thread. Reply with "
                 "--reply-to MESSAGE_ID (plus --reply-account ACCOUNT when the "
                 "thread is in another of Pablo's mailboxes).")
    if subject is None:
        if parent_headers is None:
            sys.exit("ERROR: --subject is required unless --reply-to is given")
        subject = _reply_subject(parent_headers)
    elif parent_headers is not None and subject != _reply_subject(parent_headers):
        # A changed subject starts a new thread for every recipient
        # (2026-10-29: a reply to BlueDot left its thread this way).
        sys.exit(f"ERROR: a reply keeps its thread's subject; omit --subject "
                 f"(it would be {_reply_subject(parent_headers)!r})")
    msg = email.message.EmailMessage()
    msg["To"] = args.to
    if args.cc:
        msg["Cc"] = args.cc
    if args.bcc:
        msg["Bcc"] = args.bcc
    msg["Subject"] = subject
    if parent_headers is not None:
        _set_reply_headers(msg, parent_headers)
    set_body(msg, _read_body(args), markdown=args.markdown)
    _add_attachments(msg, getattr(args, "attach", []))
    return base64.urlsafe_b64encode(msg.as_bytes()).decode().rstrip("="), thread_id


def _with_thread(body, thread_id):
    if thread_id:
        body["threadId"] = thread_id
    return body


def cmd_query(args):
    params = {"q": args.query, "maxResults": str(args.max)}
    out = api_request(
        "GET",
        f"{API}/messages?" + "&".join(f"{k}={_qs(v)}" for k, v in params.items()),
        account=args.account,
    )
    for m in out.get("messages", []) or []:
        meta = api_request(
            "GET",
            f"{API}/messages/{m['id']}?format=metadata&metadataHeaders=From&metadataHeaders=Subject&metadataHeaders=Date",
            account=args.account,
        )
        h = _headers(meta)
        print(f"{m['id']}\t{h.get('from', '?')}\t{h.get('date', '?')}\t{h.get('subject', '?')}")


def cmd_whoami(args):
    # Gmail's profile endpoint accepts the same Gmail scopes as mailbox reads;
    # OAuth userinfo would require a separate identity grant.
    out = api_request("GET", f"{API}/profile", account=args.account)
    address = out.get("emailAddress")
    if not address:
        sys.exit("ERROR: Gmail profile did not return an email address")
    print(address)


def cmd_preflight(args):
    problems = preflight(args.account)
    if problems:
        sys.exit("ERROR: " + "; ".join(problems))
    print("ok")


def cmd_get(args):
    msg = api_request(
        "GET", f"{API}/messages/{args.id}?format={args.format}", account=args.account
    )
    if args.format == "metadata":
        _print_yaml(_headers(msg))
        return
    if args.format == "raw":
        print(msg.get("raw", ""))
        return
    h = _headers(msg)
    for k in ("from", "to", "cc", "date", "subject"):
        if k in h:
            print(f"{k.title()}: {h[k]}")
    print(f"Message-ID: {msg['id']}")
    print(f"Thread-ID: {msg.get('threadId')}")
    if msg.get("labelIds"):
        print(f"Labels: {', '.join(msg['labelIds'])}")
    print()
    print(_decode_body(msg.get("payload", {})))
    attachments = _list_attachments(msg.get("payload", {}))
    if attachments:
        print()
        print("Attachments:")
        for a in attachments:
            print(f"  - {a['filename']} ({a['mimeType']}, {a['size']} bytes) id={a['attachmentId']}")


def cmd_raw(args):
    msg = api_request("GET", f"{API}/messages/{args.id}?format=full", account=args.account)
    print(json.dumps(msg, indent=2))


def cmd_attachment(args):
    out = api_request(
        "GET",
        f"{API}/messages/{args.message_id}/attachments/{args.attachment_id}",
        account=args.account,
    )
    data = base64.urlsafe_b64decode(out["data"] + "=" * (-len(out["data"]) % 4))
    with open(args.output, "wb") as f:
        f.write(data)
    print(f"Wrote {len(data)} bytes to {args.output}")


def cmd_archive(args):
    api_request(
        "POST",
        f"{API}/messages/{args.id}/modify",
        body={"removeLabelIds": ["INBOX"]},
        account=args.account,
    )
    print(f"Archived {args.id}")


def cmd_draft(args):
    raw, thread_id = _build_message(args)
    out = api_request(
        "POST",
        f"{API}/drafts",
        body={"message": _with_thread({"raw": raw}, thread_id)},
        account=args.account,
    )
    print(out["id"])


def _prefixed_body(args, tool):
    """Check --reviewed and drop any [agent] prefix: email never carries it
    (agent_prefix.py)."""
    import agent_prefix
    args.body = agent_prefix.apply(_read_body(args), args.reviewed, tool,
                                   args.programmatic, email=True)
    args.body_file = None


def cmd_send(args):
    _prefixed_body(args, "gmail.py send")
    raw, thread_id = _build_message(args)
    out = api_request(
        "POST",
        f"{API}/messages/send",
        body=_with_thread({"raw": raw}, thread_id),
        account=args.account,
    )
    print(out["id"])


def cmd_reply(args):
    _prefixed_body(args, "gmail.py reply")
    thread_id, h = _reply_context(args.id, args.account)
    msg = email.message.EmailMessage()
    msg["To"] = args.to or h.get("from", "")
    msg["Subject"] = _reply_subject(h)
    _set_reply_headers(msg, h)
    set_body(msg, _read_body(args), markdown=args.markdown)
    _add_attachments(msg, args.attach)
    raw = base64.urlsafe_b64encode(msg.as_bytes()).decode().rstrip("=")
    out = api_request(
        "POST",
        f"{API}/messages/send",
        body=_with_thread({"raw": raw}, thread_id),
        account=args.account,
    )
    print(out["id"])


def cmd_send_draft(args):
    out = api_request(
        "POST", f"{API}/drafts/send", body={"id": args.id}, account=args.account
    )
    print(out["id"])


def cmd_delete_draft(args):
    api_request("DELETE", f"{API}/drafts/{args.id}", account=args.account)
    print(f"Deleted draft {args.id}")


def _account_parser(default):
    parser = argparse.ArgumentParser(add_help=False)
    kwargs = {}
    if default is argparse.SUPPRESS:
        kwargs["default"] = argparse.SUPPRESS
    else:
        kwargs["default"] = default
    parser.add_argument(
        "--account",
        choices=ACCOUNTS,
        help="Which Google Workspace account to authenticate as (default: personal).",
        **kwargs,
    )
    return parser


def build_parser():
    # The root parser owns the default. Subparsers accept --account too, but must
    # not overwrite a value supplied before the subcommand.
    root_account = _account_parser("personal")
    sub_account = _account_parser(argparse.SUPPRESS)

    p = argparse.ArgumentParser(description="Gmail API wrapper", parents=[root_account])
    sub = p.add_subparsers(dest="cmd", required=True)

    q = sub.add_parser("query", parents=[sub_account])
    q.add_argument("query")
    q.add_argument("--max", type=int, default=20)
    q.set_defaults(func=cmd_query)

    who = sub.add_parser("whoami", parents=[sub_account])
    who.set_defaults(func=cmd_whoami)

    pre = sub.add_parser(
        "preflight", parents=[sub_account],
        help="Check, reading no credential and calling no API, that this "
             "environment can load the account's credentials.")
    pre.set_defaults(func=cmd_preflight)

    g = sub.add_parser("get", parents=[sub_account])
    g.add_argument("id")
    g.add_argument("--format", choices=["full", "metadata", "raw"], default="full")
    g.set_defaults(func=cmd_get)

    r = sub.add_parser("raw", parents=[sub_account])
    r.add_argument("id")
    r.set_defaults(func=cmd_raw)

    a = sub.add_parser("attachment", parents=[sub_account])
    a.add_argument("message_id")
    a.add_argument("attachment_id")
    a.add_argument("output")
    a.set_defaults(func=cmd_attachment)

    arc = sub.add_parser("archive", parents=[sub_account])
    arc.add_argument("id")
    arc.set_defaults(func=cmd_archive)

    for name, fn in [("draft", cmd_draft), ("send", cmd_send)]:
        s = sub.add_parser(name, parents=[sub_account])
        s.add_argument("--to", required=True)
        s.add_argument("--subject", help="required unless --reply-to is given")
        s.add_argument(
            "--reply-to",
            dest="reply_to",
            metavar="MESSAGE_ID",
            help="thread the message as a reply to this Gmail message ID",
        )
        s.add_argument(
            "--reply-account",
            dest="reply_account",
            choices=ACCOUNTS,
            help="the account whose mailbox holds --reply-to, when it is not "
                 "the sending account (e.g. a thread in the personal Gmail "
                 "answered from baish)",
        )
        s.add_argument("--body")
        s.add_argument("--body-file", dest="body_file")
        s.add_argument("--cc")
        s.add_argument("--bcc")
        s.add_argument("--attach", action="append", default=[])
        s.add_argument("--markdown", action="store_true",
                       help="render the body as Markdown in the HTML part (every automated "
                            "email to Pablo: service-access.md, Gmail)")
        if name == "send":
            s.add_argument("--reviewed", metavar="FILE",
                           help="Pablo approved this exact body in review FILE: send it without the [agent] prefix")
            s.add_argument("--programmatic", action="store_true",
                           help='a step of a skill or other programmatic path is sending this: no [agent] prefix (agent_prefix.py)')
        s.set_defaults(func=fn)

    rep = sub.add_parser("reply", parents=[sub_account])
    rep.add_argument("id")
    rep.add_argument("--to")
    rep.add_argument("--body")
    rep.add_argument("--body-file", dest="body_file")
    rep.add_argument("--attach", action="append", default=[])
    rep.add_argument("--markdown", action="store_true",
                     help="render the body as Markdown in the HTML part (every automated "
                          "email to Pablo: service-access.md, Gmail)")
    rep.add_argument("--reviewed", metavar="FILE",
                     help="Pablo approved this exact body in review FILE: send it without the [agent] prefix")
    rep.add_argument("--programmatic", action="store_true",
                     help='a step of a skill or other programmatic path is sending this: no [agent] prefix (agent_prefix.py)')
    rep.set_defaults(func=cmd_reply)

    sd = sub.add_parser("send-draft", parents=[sub_account])
    sd.add_argument("id")
    sd.set_defaults(func=cmd_send_draft)

    dd = sub.add_parser("delete-draft", parents=[sub_account])
    dd.add_argument("id")
    dd.set_defaults(func=cmd_delete_draft)

    return p


def main():
    args = build_parser().parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
