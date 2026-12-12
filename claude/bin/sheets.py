#!/usr/bin/env python3
"""sheets.py — thin Google Sheets API wrapper for one of two Google Workspace accounts.

Replaces the sheets_* tools from the (former) google-workspace-epoch MCP
server. Auth is shared with gmail.py via _gworkspace_auth.py.

Pass --account {epoch,personal,baish} on any subcommand. Default is `personal`, as in gdoc.

A "spreadsheet ID" is the long string in a Sheets URL:
  https://docs.google.com/spreadsheets/d/<ID>/edit
A "range" is A1 notation, optionally prefixed with the sheet name:
  Sheet1!A1:C10  |  A:A  |  Quarterly!B2

Usage:
  sheets.py [--account epoch|personal|baish] read <spreadsheet-id> <range> [--format=tsv|json]
      Print the cell values. Default format=tsv (one row per line, tab separated).
  sheets.py [--account ...] write <spreadsheet-id> <range>
      Read TSV from stdin and write into the range. One line = one row.
  sheets.py [--account ...] append <spreadsheet-id> <range>
      Read TSV from stdin and append rows after existing data in the range.
  sheets.py [--account ...] clear <spreadsheet-id> <range>
      Clear cell values in the range.
  sheets.py [--account ...] add-sheet <spreadsheet-id> <title>
      Add a new sheet (tab) to an existing spreadsheet. Prints the new sheet ID.
  sheets.py [--account ...] delete-sheet <spreadsheet-id> <sheet-id>
      Delete a sheet by its numeric sheet ID.
  sheets.py [--account ...] create <title>
      Create a new spreadsheet. Prints the new spreadsheet ID.
  sheets.py [--account ...] info <spreadsheet-id>
      Print sheet titles and IDs.
"""

import argparse
import json
import os
import sys
import urllib.parse

sys.dont_write_bytecode = True  # keep __pycache__ out of the Drive-synced tree

sys.path.insert(0, os.path.dirname(__file__))
from _gworkspace_auth import api_request  # noqa: E402

API = "https://sheets.googleapis.com/v4/spreadsheets"


def _qs(v):
    return urllib.parse.quote(str(v), safe="")


def cmd_read(args):
    out = api_request(
        "GET",
        f"{API}/{args.spreadsheet_id}/values/{_qs(args.range)}",
        account=args.account,
    )
    values = out.get("values", [])
    if args.format == "json":
        print(json.dumps(values))
        return
    for row in values:
        print("\t".join(str(c) for c in row))


def cmd_write(args):
    rows = [line.split("\t") for line in sys.stdin.read().splitlines()]
    api_request(
        "PUT",
        f"{API}/{args.spreadsheet_id}/values/{_qs(args.range)}?valueInputOption=USER_ENTERED",
        body={"values": rows},
        account=args.account,
    )
    print(f"Wrote {len(rows)} rows to {args.range}")


def cmd_append(args):
    rows = [line.split("\t") for line in sys.stdin.read().splitlines()]
    api_request(
        "POST",
        f"{API}/{args.spreadsheet_id}/values/{_qs(args.range)}:append?valueInputOption=USER_ENTERED",
        body={"values": rows},
        account=args.account,
    )
    print(f"Appended {len(rows)} rows to {args.range}")


def cmd_clear(args):
    api_request(
        "POST",
        f"{API}/{args.spreadsheet_id}/values/{_qs(args.range)}:clear",
        body={},
        account=args.account,
    )
    print(f"Cleared {args.range}")


def cmd_add_sheet(args):
    out = api_request(
        "POST",
        f"{API}/{args.spreadsheet_id}:batchUpdate",
        body={"requests": [{"addSheet": {"properties": {"title": args.title}}}]},
        account=args.account,
    )
    new_id = out["replies"][0]["addSheet"]["properties"]["sheetId"]
    print(new_id)


def cmd_delete_sheet(args):
    api_request(
        "POST",
        f"{API}/{args.spreadsheet_id}:batchUpdate",
        body={"requests": [{"deleteSheet": {"sheetId": int(args.sheet_id)}}]},
        account=args.account,
    )
    print(f"Deleted sheet {args.sheet_id}")


def cmd_create(args):
    out = api_request(
        "POST", API, body={"properties": {"title": args.title}}, account=args.account
    )
    print(out["spreadsheetId"])


def cmd_info(args):
    out = api_request(
        "GET", f"{API}/{args.spreadsheet_id}?fields=sheets.properties", account=args.account
    )
    for s in out.get("sheets", []):
        p = s["properties"]
        print(f"{p['sheetId']}\t{p['title']}")


def _account_parser(default):
    parser = argparse.ArgumentParser(add_help=False)
    kwargs = {}
    if default is argparse.SUPPRESS:
        kwargs["default"] = argparse.SUPPRESS
    else:
        kwargs["default"] = default
    parser.add_argument(
        "--account",
        choices=["epoch", "personal", "baish"],
        help="Which Google Workspace account to authenticate as (default: personal).",
        **kwargs,
    )
    return parser


def build_parser():
    root_account = _account_parser("personal")
    sub_account = _account_parser(argparse.SUPPRESS)

    p = argparse.ArgumentParser(description="Google Sheets API wrapper", parents=[root_account])
    sub = p.add_subparsers(dest="cmd", required=True)

    r = sub.add_parser("read", parents=[sub_account])
    r.add_argument("spreadsheet_id")
    r.add_argument("range")
    r.add_argument("--format", choices=["tsv", "json"], default="tsv")
    r.set_defaults(func=cmd_read)

    # `write` and `append` take their cell values on stdin, which is easy to
    # miss: the argument list stops at the range, so the obvious reading is that
    # the value is a third positional. Say so in --help.
    stdin_values_help = (
        "Reads cell values from stdin: one spreadsheet row per line, columns\n"
        "separated by tabs. The values are not command-line arguments.\n"
        "\n"
        "  printf 'new value\\n' | sheets.py write SPREADSHEET_ID C8\n"
        "  printf 'a\\tb\\nc\\td\\n' | sheets.py write SPREADSHEET_ID A1:B2"
    )

    for name, fn in [("write", cmd_write), ("append", cmd_append), ("clear", cmd_clear)]:
        s = sub.add_parser(
            name,
            parents=[sub_account],
            description=None if fn is cmd_clear else stdin_values_help,
            formatter_class=argparse.RawDescriptionHelpFormatter,
        )
        s.add_argument("spreadsheet_id")
        s.add_argument("range")
        s.set_defaults(func=fn)

    a = sub.add_parser("add-sheet", parents=[sub_account])
    a.add_argument("spreadsheet_id")
    a.add_argument("title")
    a.set_defaults(func=cmd_add_sheet)

    d = sub.add_parser("delete-sheet", parents=[sub_account])
    d.add_argument("spreadsheet_id")
    d.add_argument("sheet_id")
    d.set_defaults(func=cmd_delete_sheet)

    c = sub.add_parser("create", parents=[sub_account])
    c.add_argument("title")
    c.set_defaults(func=cmd_create)

    i = sub.add_parser("info", parents=[sub_account])
    i.add_argument("spreadsheet_id")
    i.set_defaults(func=cmd_info)

    return p


def main():
    args = build_parser().parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
