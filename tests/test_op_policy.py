"""Case table for the 1Password broker output policy (claude/hooks/lib-op-policy.py).

Both hook copies of the module must agree. Every row here is a command an
agent could type into a Bash tool call; the expected decision follows the
allowlist in docs/plans/2026-09-02-secret-guard-op-output-policy.md.
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

DOTFILES = Path("/Users/pablostafforini/repos/dotfiles")
MODULES = {
    "claude": DOTFILES / "claude" / "hooks" / "lib-op-policy.py",
}


def load(path: Path):
    spec = importlib.util.spec_from_file_location(path.stem.replace("-", "_") + path.parent.parent.name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[spec.name] = module  # dataclasses resolve the defining module by name
    spec.loader.exec_module(module)
    return module


ALLOW = [
    # share links restricted to named recipients: the standard way to hand a secret to someone
    "op-desktop item share abc --vault Employee --account tln-team.1password.com --emails recipient@example.com --expires-in 7d",
    "op-desktop item share abc --emails=recipient@example.com",
    "op-desktop item share abc --emails first@example.com,second@example.org",
    # run: masked provisioning of a process
    "op-automations run --env-file=.env.op -- true",
    "op-automations run --env-file .env.op -- python3 script.py --flag",
    "DATA_DIR=/tmp/d op-automations run --env-file .env.op -- /usr/bin/python3 bridge.py --redraft 2> /tmp/err.txt",
    "op-automations run --env-file /Users/x/repo/.env.op -- /usr/bin/python3 /Users/x/repo/bridge.py --redraft --actor 'claude[bot]'",
    "op-automations --account acct run --env-file .env.op -- true",
    'op-automations run --env-file "$ROOT/.env.op" -- python3 "$ROOT/bridge.py" --redraft',
    "op-automations read op://Automations/$REF/credential > /tmp/x",
    "cd ~/repos/x && op-automations run --env-file .env.op -- make test",
    'op-automations run --env-file .env.op -- python3 bridge.py > "$S/out.txt" 2> "$S/err.txt"',
    # read: captured, filed, or consumed
    "op-automations read op://Automations/Example/credential > /dev/null",
    "op-desktop read op://Employee/Example/credential > /tmp/token.txt",
    "op-automations read op://Automations/Example/credential --out-file /tmp/token.txt",
    'X=$(op-automations read op://Automations/X/credential); curl -H "Authorization: Bearer $X" https://api.example',
    'TOKEN=$(op-automations read op://Automations/X/credential)\ncurl -H "Authorization: Bearer $TOKEN" https://api.example',
    'curl -H "Authorization: Bearer $(op-automations read op://Automations/X/credential)" https://api.example',
    "op-automations read op://Automations/X/credential | pbcopy",
    "op-automations read op://Automations/X/credential | gh secret set MY_SECRET --repo o/r",
    "op-automations read op://Automations/X/credential | wrangler secret put TOKEN",
    "op-automations read op://Automations/X/credential | docker login ghcr.io -u me --password-stdin",
    # the op-automations account selector changes no shape
    'op-automations @personal read "op://Automation/x/credential" > /tmp/token.txt',
    'X=$(op-automations @tlon read op://Automation/X/credential); curl -H "Authorization: Bearer $X" https://api.example',
    "op-automations @personal run --env-file .env.op -- python3 script.py",
    "op-automations @epoch read op://Automations/X/credential --out-file /tmp/token.txt",
    "op-automations @personal read op://Automation/X/credential | gh secret set MY_SECRET -R o/r",
    # the broker's cached read takes read's shapes; forget prints nothing
    'X=$(op-automations @personal cache read op://Automation/X/credential); curl -H "Authorization: Bearer $X" https://api.example',
    "op-automations cache read --ttl 1h op://Automations/X/credential > /tmp/token.txt",
    "op-automations @tlon cache read op://Automation/X/credential | pbcopy",
    "op-automations @forethought read op://Automation/X/credential > /tmp/token.txt",
    "op-automations @personal cache forget op://Automation/X/credential",
    # help, account state and the broker's own path
    "op-automations run --help", "op-desktop item get --help", "op-automations @personal item --help",
    "command -v op-automations", "command -v op-desktop && ls",
    "op-desktop account get --format=json | jq -r .state",
    "op-desktop account get --account x --format=json | jq '{state, type, name}'",
    "op-desktop item list --format=json | jq '.[] | {id, state}'",
    "op-desktop item get abc --format=json | jq '{title, labels: [.fields[].label]}'",
    # item output limited to metadata: filters agents have used
    "op-desktop item get a --format=json | jq -c '[.fields[].label]'",
    "op-desktop item get a --format=json | jq '{title, category, fields: [.fields[] | {label, type, purpose}]}'",
    "op-desktop item get a --format=json | jq '{id, vault, fields: [.fields[] | {id, label, type}]}'",
    "op-desktop item get a --format=json | jq -c '{fields:[.fields[].label], updated:.updated_at, created:.created_at}'",
    "op-desktop item get a --format=json | jq -r '.id, .title, .state'",
    'op-desktop item get a --format=json | jq \'[.[] | select(.title|test("x";"i")) | {id, title, vault: .vault.name, category}]\'',
    'op-desktop item get a --format=json | jq -r \'.[] | select(.title|test("a|b";"i")) | "\\(.id) \\(.vault.name) | \\(.title)"\'',
    'op-desktop item get a --format=json | jq \'[.[] | select(.title=="x")][0].id\'',
    "op-desktop item get a --format=json | jq 'map(.title)'",
    "op-desktop item get a --format=json | jq 'sort_by(.updated_at) | .[-1].title'",
    'op-desktop item get a --format=json | jq \'[.[] | select(.title|test("x"))] | length\'',
    'op-desktop item get a --format=json | jq \'.fields[] | select(.label == "x") | .id\'',
    'op-desktop item get a --format=json | jq \'.state // "ACTIVE"\'',
    "op-desktop item list --format=json | jq '[.[] | {id,title}]'",
    "op-desktop item get abc --format=json | jq '[.fields[] | {label,purpose,type}]'",
    "op-desktop item get abc --format=json | jq -r '.title'",
    "op-desktop item get abc --format=json > /tmp/item.json",
    "op-automations item list --vault Automations --format=json | jq -r '.[].title'",
    # documents and inject to files
    "op-desktop document get abc --out-file /tmp/key.json",
    "op-desktop document get abc > /tmp/key.json",
    "op-automations inject --in-file=.env.op --out-file=/tmp/env",
    "op-desktop document create /tmp/key.json --title Example --vault Automations",
    # writes without --format
    "op-desktop item create --vault Automations --title Example --category login",
    "op-desktop item edit abc 'credential[password]=x'",
    "echo '{}' | op-desktop item create --vault Automations",
    "op-desktop item delete abc --archive",
    # metadata
    "op-desktop --status",
    "op-desktop --stop",
    "op-automations whoami",
    "op-automations @personal service-account ratelimit",
    "op-desktop vault list",
    "op-desktop user list",
    # membership/permission listings carry no secret values
    "op-desktop vault user list Operations --format=json",
    'op-desktop vault user list "Operations" --format=json | python3 -c "import json,sys; print(len(json.load(sys.stdin)))"',
    "op-desktop vault group list Operations --format=json",
    "op-desktop group user list 'Team Members' --format=json",
    # vault access grants print permission flags, not secret values
    'op-desktop vault user grant --vault "Impact assessment" --user member@example.com --permissions view_items,view_and_copy_passwords',
    "op-desktop vault user revoke --vault Operations --user someone@epoch.ai",
    "op-desktop item template list",
    "op-desktop document list --vault Automations",
    # inert documentation
    "bash -n bin/op-automations",
    "/bin/bash -n '/Users/pablostafforini/repos/dotfiles/bin/op-automations'",
    "ls -l /Users/pablostafforini/bin/op-automations '/Users/pablostafforini/repos/dotfiles/bin/op-automations'",
    "/bin/ls -l op-desktop",
    "stat op-automations",
    "readlink /Users/pablostafforini/bin/op-desktop",
    # a broker *path* read by a text tool is its source being read
    "cat bin/op-automations",
    "cat ~/repos/dotfiles/bin/op-automations",
    "sed -n 1,200p ~/repos/dotfiles/bin/op-automations",
    "head -50 bin/op-automations | grep exec",
    "wc -l bin/op-automations bin/op-desktop",
    "diff bin/op-automations bin/op-desktop",
    "shellcheck bin/op-automations",
    "rg 'pbpaste' docs",
    "rg 'op-automations' docs",
    "git commit -m 'docs: op-desktop read and pbpaste'",
    "git commit -m 'guard: deny OP_RUN_NO_MASKING overrides on op-automations run'",
    "rg OP_RUN_NO_MASKING claude/hooks",
    "bash -c 'echo op-automations read'",
    "sudo echo op-automations read",
    "/bin/echo op-automations read",
    "FOO=x echo op-automations read",
    "echo op-automations read",
    "python3 -c 'print(\"op-automations\")'",
    "make sync-models",
    "case x in *) true ;; esac",
    "copy-slack-draft --file \"$TMPFILE\"\nrc=$?\nrm -f \"$TMPFILE\"\nexit $rc",
]

DENY = [
    "op-automations run --help -- env", "op-automations read op://a/b/c --help", "op-automations cache read --help",
    "op-automations --format json read --help", "op-desktop item get abc --help --reveal",
    "which op-automations", "type op-desktop", "$(command -v op-automations) read op://a/b/c",
    "command -v op-automations | xargs -I{} {} read op://a/b/c", "command op-automations read op://a/b/c",
    "op-desktop account get --format=json", "op-desktop account get --format=json | jq .",
    "op-desktop account get --format=json | jq '.state, .'", "op-desktop account get --format=json | jq .state --args .",
    # a URL field has held a key (docs/secret-guard.md, 08-20)
    "op-desktop item list --format=json | jq '.[].urls'", "op-desktop item get a --format=json | jq '.urls[].href'",
    "op-desktop item get a --format=json | jq .additional_information",
    # metadata keys alone, but a whole field or item in the output or in an error message
    "op-desktop item get a --format=json | jq '.fields'",
    "op-desktop item get a --format=json | jq '.fields[]'",
    "op-desktop item get a --format=json | jq '.fields[0]'",
    "op-desktop item get a --format=json | jq '.fields[0:2]'",
    "op-desktop item get a --format=json | jq '.title, .[]'",
    "op-desktop item get a --format=json | jq '.title, .'",
    "op-desktop item get a --format=json | jq '{title: .}'",
    "op-desktop item get a --format=json | jq '{fields}'",
    "op-desktop item get a --format=json | jq '.vault, .'",
    'op-desktop item get a --format=json | jq \'.[] | select(.title == "x")\'',
    'op-desktop item get a --format=json | jq \'.fields[] | select(.label == "x")\'',
    'op-desktop item get a --format=json | jq \'.fields | map(select(.id == "x"))\'',
    "op-desktop item get a --format=json | jq '[.title, .fields[0]]'",
    'op-desktop item get a --format=json | jq \'"\\(.fields) \\(.title)"\'',
    "op-desktop item get a --format=json | jq '.fields | first'",
    "op-desktop item get a --format=json | jq '.fields | sort_by(.label)'",
    "op-desktop item get a --format=json | jq '.title // .'",
    "op-desktop item get a --format=json | jq '.fields[] as $x | $x | .label, $x'",
    "op-desktop item get a --format=json | jq 'if .title then . else .id end'",
    "op-desktop item get a --format=json | jq 'reduce .fields[] as $f (.id; $f)'",
    "op-desktop item get a --format=json | jq '.fields | add'",
    "op-desktop item get a --format=json | jq '[.fields[] | .[]] | .[].label'",
    "op-desktop item get a --format=json | jq '.title + .fields[0]'",
    'op-desktop item get a --format=json | jq \'{title, "type": .fields}\'',
    'op-desktop item get a --format=json | jq \'.["fields"], .title\'',
    "op-desktop item get a --format=json | jq '.fields[].label | error'",
    "op-desktop item get a --format=json | jq '{title: .} | .title'",
    "op-desktop item get a --format=json | jq '[.fields[]] | .[]'",
    'op-desktop item get a --format=json | jq \'.fields | select(.[0].id == "x")\'',
    "op-desktop item get a --format=json | jq '.title | debug, .id'",
    "op-desktop item get a --format=json | jq -R '.title'",
    'op-desktop item get a --format=json | jq .title -f program',
    "op-desktop item get a --format=json | jq '.title | .id, (.fields'",
    'op-desktop item get a --format=json | jq \'.fields[] | sort | length\'',
    'op-desktop item get a --format=json | jq \'.[] | reverse | length\'',
    # a renamed output may hold only a plain metadata value
    "op-desktop item get a --format=json | jq '{title, x: .}'", "op-desktop item get a --format=json | jq '{title, x: .fields}'",
    "op-desktop item get a --format=json | jq '{title, x: .fields[]}'",
    "op-desktop item get a --format=json | jq '{title, x: .fields[].totp}'",
    # bare or effectively bare reads
    "op-automations read op://Automations/Example/credential",
    "op-automations read op://Automations/Example/credential 2>/dev/null",
    "op-automations read op://Automations/X/credential && echo done",
    "op-automations --account acct read op://Automations/X/credential",
    "op-automations read op://Automations/X/credential > /dev/stdout",
    "op-automations read op://Automations/X/credential >&2",
    "op-automations read op://Automations/X/credential --out-file /dev/stderr",
    "op-automations read op://Automations/X/credential | cat",
    "op-automations read op://Automations/X/credential | tee /tmp/x",
    "op-automations read op://Automations/X/credential | head -c 4",
    "op-automations read op://Automations/X/credential | base64",
    # position tricks
    "true | op-automations read op://Automations/X/credential",
    "{ op-automations read op://Automations/X/credential; }",
    "if true; then op-automations read op://Automations/X/credential; fi",
    "! op-automations read op://Automations/X/credential",
    "cat <(op-automations read op://Automations/X/credential)",
    "diff <(op-automations read op://A/x/c) /tmp/f",
    "find . -exec op-automations read op://A/x/c ;",
    "xargs op-automations",
    # captured then printed in the same call
    "echo $(op-automations read op://Automations/X/credential)",
    "echo `op-desktop read op://Employee/X/credential`",
    "echo $(op-desktop item list)",
    "X=$(op-automations read op://Automations/X/credential); printf '%s\\n' \"$X\"",
    "X=$(op-automations read op://Automations/X/credential)\necho \"$X\"",
    "X=$(op-automations read op://Automations/X/credential) && cat <<< \"$X\"",
    "X=$(op-automations read op://Automations/X/credential); python3 -c \"print('$X')\"",
    "X=$(op-automations read op://Automations/X/credential); echo hi > \"$X\"",
    "X=$(op-automations read op://Automations/X/credential); Y=X; echo \"${!Y}\"",
    "X=$(op-automations read op://Automations/X/credential | tee /tmp/x)",
    # run that can print its environment or disable masking
    "op-automations run --env-file=.env.op -- printenv SECRET",
    "op-automations run --env-file=.env.op -- env",
    "op-automations run --env-file=.env.op -- bash -c 'echo $SECRET'",
    "op-automations run --no-masking --env-file=.env.op -- true",
    "op-automations --cache=false run -- printenv SECRET",
    "OP_RUN_NO_MASKING=1 op-automations run --env-file=.env.op -- true",
    "OP_RUN_NO_MASKING=1 make sync-models",
    "export OP_RUN_NO_MASKING=true; op-automations run --env-file=.env.op -- true",
    "env OP_RUN_NO_MASKING=1 op-automations run --env-file=.env.op -- true",
    "OP_SERVICE_ACCOUNT_TOKEN= op-automations run --env-file=.env.op -- true",
    "op-automations run --env-file=.env.op",
    "X=$(op-automations run --env-file=.env.op -- ./print-token)",
    # subcommands that print credentials, and anything unclassified
    "op-automations inject --in-file=.env.op",
    "op-automations inject --in-file=.env.op --out-file=/dev/stdout",
    "op-desktop document get abc",
    "op-desktop --no-color document get abc",
    "op-automations item share abc --emails recipient@example.com",
    # unrestricted share links open for anyone holding them
    "op-desktop item share abc",
    "op-desktop item share abc --expires-in 7d",
    "op-desktop item share abc --emails",
    "op-desktop item share abc --emails --expires-in 7d",
    "op-desktop signin --raw",
    "op-desktop signin",
    "op-desktop environment read blgexucrwfr2dtsxe2q4uu7dp4",
    "op-desktop service-account create Example --raw",
    "op-desktop events-api create Example",
    "op-desktop connect token create server",
    "op-desktop connect server create server",
    "op-desktop frobnicate",
    "op-automations",
    "op-desktop item list --format=json",
    "op-desktop item get abc --vault Finance --format=json",
    "op-automations item list --vault Automations --format=json",
    "op-automations item list --vault Automations",
    "op-desktop --format=json item get abc",
    "op-desktop item list --format=json | jq .",
    "op-desktop item list --format=json | jq '.[]'",
    "op-desktop item get abc --format=json | jq '.fields[].value'",
    "op-desktop item get abc --format=json | jq 'to_entries'",
    "op-desktop item get abc --format=json | jq '{id,title}' > /dev/stderr",
    "op-desktop item get abc --fields label=password",
    "op-desktop item create --vault Automations --title Example --format=json",
    "op-desktop item edit abc --format json",
    "op-automations item get abc --reveal",
    "op-automations item get abc --reveal 2>/dev/null",
    "op-desktop item edit abc --reveal",
    # indirection and interpreters
    "bash -n +n bin/op-automations",
    "bash bin/op-automations read op://Automations/X/credential",
    "bash -c 'op-automations read op://Automations/X/credential'",
    "ls -l op-automations; op-automations read op://Automations/X/credential",
    "ls op-desktop | xargs op-desktop read op://Employee/X/credential",
    "find . -name op-automations -exec op-automations read op://Automations/X/credential ;",
    "sh /Users/pablostafforini/bin/op-automations read op://Automations/X/credential",
    "/opt/homebrew/bin/bash -c 'op-automations read op://Automations/X/credential'",
    "env bash -c 'op-automations read op://Automations/X/credential'",
    "sudo bash -c 'op-automations run --env-file .env.op -- true'",
    "bash -c 'f(){ op-automations read op://Automations/X/credential; }; f'",
    "bash -c 'echo > >(op-automations read op://Automations/X/credential)'",
    "eval 'op-automations read op://Automations/X/credential'",
    'OP=op-automations; "$OP" read op://Automations/X/credential',
    "OP='op-automations'; \"$OP\" read op://Automations/X/credential",
    "OP=$(which op-automations); \"$OP\" read op://Automations/X/credential",
    "$(command -v op-automations) read op://Automations/X/credential",
    '"$(type -P op-automations)" read op://Automations/X/credential',
    "/Users/pablostafforini/bin/op-automations read op://Automations/X/credential",
    # a text tool feeding an interpreter runs what it reads
    "cat bin/op-automations | bash -s read op://Automations/X/credential",
    "sed -n p bin/op-automations | sh -s read op://Automations/X/credential",
    "grep '' bin/op-automations | bash -s read op://Automations/X/credential",
    "cat bin/op-automations | source /dev/stdin read op://Automations/X/credential",
    "cat bin/op-automations | $RUNNER read op://Automations/X/credential",
    "cp bin/op-automations /tmp/x",
    "which op-automations",
    "op-'automations' read op://Automations/X/credential",
    "op\\-automations read op://Automations/X/credential",
    "env -u echo op-automations read op://Automations/X/credential",
    "op-automations $SUB op://Automations/X/credential > /tmp/x",
    'X=$(op-automations read op://Automations/X/credential); op-automations read op://Automations/Y/credential --out-file "$X"',
    # the account selector does not relax a shape, and only known selectors pass
    'op-automations @personal read "op://Automation/x/credential"',
    "op-automations @tlon read op://Automation/X/credential | cat",
    "echo $(op-automations @tlon read op://Automation/X/credential)",
    "op-automations @personal run --env-file=.env.op -- printenv SECRET",
    'op-automations @bogus read "op://Automation/x/credential" > /tmp/token.txt',
    "op-automations @$ACCT read op://Automation/X/credential > /tmp/token.txt",
    "op-automations @personal @tlon read op://Automation/X/credential > /tmp/token.txt",
    "op-desktop @personal read op://Employee/X/credential > /tmp/token.txt",
    # a cached read prints the secret as a plain read would
    "op-automations @personal cache read op://Automation/X/credential",
    "op-automations cache read op://Automations/X/credential | cat",
    "echo $(op-automations cache read op://Automations/X/credential)",
    "op-automations cache read op://Automations/X/credential --out-file /tmp/token.txt",
    "op-automations --debug cache read op://Automations/X/credential > /tmp/token.txt",
    "op-desktop cache read op://Employee/X/credential > /tmp/token.txt",
    "op-automations cache dump op://Automations/X/credential",
]


class OpPolicyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.modules = {name: load(path) for name, path in MODULES.items()}

    def check(self, command: str, expected: str) -> None:
        for name, module in self.modules.items():
            with self.subTest(copy=name, command=command):
                result = module.decide(command)
                self.assertEqual(result["decision"], expected, result.get("reason"))

    def test_allowed_shapes(self):
        for command in ALLOW:
            self.check(command, "allow")

    def test_denied_shapes(self):
        for command in DENY:
            self.check(command, "deny")

if __name__ == "__main__":
    unittest.main()
