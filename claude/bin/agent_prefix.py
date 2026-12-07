"""The [agent] prefix on messages an agent sends under Pablo's name.

Rule (~/repos/forethought/AGENTS.md, "Messages you send"): within Forethought,
meaning when the tool runs in that folder or below or the message goes to a
Forethought destination (the forethought Slack workspace), a message starts with
"[agent] " only when Pablo asked an agent, in an interactive session, to send
it.  A message sent as a step of a skill or another programmatic path, and text
Pablo approved in a review file, go out under his own name.  Outside that folder
no message carries the prefix by default, but one the agent typed at the start
of the text, because Pablo asked for it, is kept (2026-11-24: a FIAS message he
wanted marked went out unmarked).  The send paths of wa-send, sgn-send, slack.py, gmail.py
and copy-slack-draft call `apply`.  Within Forethought the prefix is the default
because interactive sends are free-form, while each programmatic send has its
command written down: --programmatic omits the prefix.  Everywhere, with
--reviewed FILE the text must appear in an item of that file that carries
Pablo's comment, or the send is refused.

The destination counts as well as the folder because a Forethought message
sent from another folder went out unmarked on 2026-11-08.

Email never carries the prefix, wherever it is sent from and even if typed
(Pablo, 2026-12-07: an email to Remote.com's onboarding team went out with it,
and outside recipients cannot know what it means).  gmail.py passes email=True.
"""

import re
import sys
from pathlib import Path

PREFIX = "[agent] "
FORETHOUGHT = Path.home() / "repos" / "forethought"


def _in_forethought() -> bool:
    return Path.cwd().resolve().is_relative_to(FORETHOUGHT.resolve())


def _norm(text: str) -> str:
    # Drop Markdown blockquote markers and collapse whitespace, so a draft
    # quoted in the review file matches the text as sent.
    lines = [re.sub(r"^\s*>\s?", "", line) for line in text.splitlines()]
    return re.sub(r"\s+", " ", " ".join(lines)).strip()


def apply(text: str, reviewed: str | None, tool: str,
          programmatic: bool = False, forethought: bool = False,
          email: bool = False) -> str:
    """Return TEXT as it must be sent, or exit if --reviewed does not hold.

    FORETHOUGHT true says the message goes to a Forethought destination, which
    brings it under the rule wherever the tool runs.  EMAIL true says the
    message is an email, which never carries the prefix.
    """
    typed = text.startswith(PREFIX)
    body = text[len(PREFIX):] if typed else text
    if programmatic:
        if reviewed:
            sys.exit(f"{tool}: --programmatic and --reviewed are alternatives; "
                     "pass the one that describes this send")
        return body
    if reviewed:
        path = Path(reviewed).expanduser()
        if not path.is_file():
            sys.exit(f"{tool}: --reviewed {reviewed}: no such file")
        content = path.read_text(errors="replace")
        # The review file is split into items by Markdown headings; Pablo
        # approves an item with a CriticMarkup comment ({>>send<<}) in it.
        sections = re.split(r"(?m)^#{1,3} ", content)
        hits = [sec for sec in sections if _norm(body) in _norm(sec)]
        if not hits:
            sys.exit(f"{tool}: the text is not in {reviewed}, so Pablo did not "
                     "approve it there; send it without --reviewed or put the "
                     "exact text in the review file")
        if not any("{>>" in sec for sec in hits):
            sys.exit(f"{tool}: the text is in {reviewed} but its item has no "
                     "comment from Pablo ({>>...<<}); send it before removing his "
                     "comment, or without --reviewed")
        return body
    if email:
        return body
    return PREFIX + body if typed or forethought or _in_forethought() else body
