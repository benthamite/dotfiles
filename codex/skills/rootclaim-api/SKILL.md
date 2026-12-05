---
name: rootclaim-api
description: Run an automated Rootclaim-style probabilistic analysis of a contested factual question with the API program in ~/repos/rootclaim, on Forethought's Anthropic key (competing hypotheses, starting probabilities, web research, evidence weighed under each hypothesis) and publish the report as a Claude artifact. Use for /rootclaim-api or "what does the Rootclaim program say about …". A plain /rootclaim or "run a Rootclaim analysis" belongs to the Forethought plugin of that name, which runs inside the session with no key; use this one only when the API program is asked for. Not for forecasts, decisions, quick opinions, or changing the program itself.
---

# Rootclaim analysis

Run the program in `~/repos/rootclaim` on one question and hand Pablo a readable
report. The program does the analysis; this skill covers choosing the wording,
running it, publishing the page and saying how far to trust it.

Each analysis costs about 7 US dollars on Forethought's Anthropic key and takes 20 to 30
minutes. Asking for an analysis of a stated question approves that one run.
For several questions at once, state the total and get a yes first.

## 1. Settle the question

Take the question from the request. Ask only if there is none.

The method suits a question when (Saar Wilf, Rootclaim's founder):

1. it is a factual controversy, not a forecast or a decision;
2. it has a discrete set of hypotheses, not a continuous quantity;
3. there is plenty of evidence;
4. informed people still disagree about the most likely answer.

If the question misses one of these, say which in one line and suggest a
wording that fits, then run the wording Pablo picks. A how-much question
("what effect did X have?") still runs, but the program cuts it into bins and
the middle bin tends to win with false confidence; say so in the reply.

Word the question neutrally and leave the hypotheses to the program: naming
them in the question steers the answer. Never reword a question to get past a
model refusal; the program handles refusals itself and reports them.

## 2. Run it

Run in the background, from the repository:

```bash
cd ~/repos/rootclaim && op-automations @forethought run --env-file .env.op -- \
  uv run python -m autoclaim.pipeline "QUESTION" --budget 25
```

- `--budget 25` allows this analysis 25 US dollars on top of what the project
  has spent. The research step sets aside 15 before it starts, so a lower cap
  stops the run there.
  If it stops with `BudgetExceeded`, report the figure and ask before raising it.
- `--as-of YYYY-MM-DD` analyses the question as of an earlier date.
- The key is read from Forethought's 1Password by the command itself. Never
  print or handle it.
- A run that fails part-way can be started again the same day with the same
  command: finished steps are replayed from the cache and not paid for twice.
  On a later day the date in the requests changes and it starts over, so say
  so before rerunning.

The last lines of output give each hypothesis's probability, the path of
`report.html`, and the cost. `result.json` beside it holds everything.

## 3. Publish the report

By default, publish `report.html` as a Claude artifact, so Pablo gets a link he
can share. Skip this only when he asked for no artifact.

- Read the report before publishing it: the page states claims about real
  people and events that the program gathered from the web, and nothing
  unread goes out under Pablo's name.
- Publish the file itself, with the question as the title. A new artifact is
  private to him; he shares it from its page.
- To revise a report already published in this session, republish to the same
  artifact, not a new one.
- Where no artifact-publishing tool is available (Codex, for instance), open
  the file in the browser in the background (`open -g PATH`) and say it was
  not published.

## 4. Report back

Lead with the answer, then the reasons, in plain language:

- the most likely hypothesis and its probability, then a small table of all
  hypotheses with starting and final probabilities;
- the two or three bodies of evidence that moved the result most;
- how far to trust it. Start from the report's own "How far to trust this"
  section, then add your own reading of the evidence weights in `result.json`:
  the same hypothesis favoured by every body of evidence, several bodies
  resting on the same facts, or a headline number far more confident than the
  evidence warrants. Give the confidence you would hold instead if it differs;
- the artifact link and the cost.

The number is a model's estimate from one run. A second run of the same
question has moved a hypothesis by as much as 20 points, so do not present
small differences as findings.
