---
name: second-opinion
description: Get a critique from Grok, Gemini or both through one API call each (`ask-model`), then adjudicate it here. Use when Pablo asks for a second opinion, another model's view, or names Grok or Gemini; for a quick critique of a plan, draft, diagnosis or argument; to break a tie between Claude and Codex; or to search X. Not for a review that must read the repository (request-review), and never on your own initiative.
---

# Second opinion from Grok and Gemini

`ask-model` sends one prompt to Grok (xAI) and Gemini (Google) in parallel
and prints both replies. Each call runs at the model's deepest reasoning level
with the provider's web search on. There is no session: the model sees only
the prompt and the files you attach, and cannot read the repository. When the
judgement depends on exploring the codebase, use `request-review` instead and
say why.

```sh
~/repos/dotfiles/claude/bin/ask-model --file PLAN.md --file CONTEXT.md \
  --out-dir "$run_dir" --prompt-file "$run_dir/prompt.md"
```

`--model grok` or `--model gemini` asks one model; `--x-search` lets Grok
search posts on X (for "what are people saying about …"); `--help` lists the
rest. A deep call can take many minutes: run it in the background and wait for
it to exit; do not poll or pipe it through `tail`. Keep the run directory
outside the repository and Drive.

## What to send

The reviewer knows nothing you do not send. Write a prompt that states what
the artifact is for, what kind of feedback is wanted, and the fixed decisions
the reviewer must treat as constraints, and attach the artifact and the
smallest set of files it depends on. Ask for findings as a numbered list, each
with the passage it concerns and why it matters, and for no rewrite unless
Pablo asked for one.

Do not send credentials, or candid material about people, pay, hiring or
management. If the artifact contains any, remove it or ask Pablo first. The
text goes to xAI and Google.

## Accounts

The keys belong to an account, and the command picks the account from the
working directory. On 11 Dec 2026 only Forethought has keys, so it runs only
from a Forethought folder and stops elsewhere. That stop is deliberate: never
pass `--account` to borrow one organisation's keys for another's work. If
Pablo wants it elsewhere, that account needs its own keys in `ask-model`'s
`ACCOUNTS`.

## Adjudicate, then report

A reply is a claim to check, not a verdict. Verify each finding against the
artifact and its sources, then class it exactly as `request-review` does
(its section 4: defect, decision conflict, preference, unfounded), with the
same protection for Pablo's fixed decisions. Where the two models disagree,
say so and say which you believe and why. Report the findings you accept, the
ones you reject with the reason, and the cost lines the command printed. Do
not send a revised artifact back for another pass unless Pablo asks.
