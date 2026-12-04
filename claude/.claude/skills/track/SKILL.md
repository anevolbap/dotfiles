---
name: track
description: Track work in Pablo's org files so it shows in his Emacs agenda ("p" Pick up view). Use when he says "track this", "add a TODO", "add to my agenda", "remind me", when a piece of work starts, changes state, stops halfway or ends, and before ending a session that made progress on tracked work.
---

# Track work in org

The goal: when Pablo opens the agenda and presses `p` (Pick up), he sees every open item with the next action to take. The `p` view lists open TODO entries (any not-done keyword) in `~/Documents/org/*.org` and `~/Documents/work/org/work.org` that have a `NEXT:` line in their body, grouped by parent heading, and shows the last `NEXT:` line under each entry.

So every tracked entry needs an open TODO keyword and a `NEXT:` line. An entry without `NEXT:` is invisible in `p`.

## Pick the file

- Paid work: `~/Documents/work/org/work.org`, under the project's top-level heading there. Same keywords and entry format as projects.org. Each top-level heading there has a `:CATEGORY:` property naming the Toggl project it is billed to (ClientCo, Labs); ClientCo work, Milestone milestone included, goes under a ClientCo-category heading. Work is code under `~/Documents/work/`, or anything that matches the routing notes at the top of work.org (read them first). This holds even when the same repo has personal entries in projects.org: decide by purpose, not by repo.
- Work tied to a repo, PR or issue (open source or personal code): `~/Documents/org/projects.org`, under the project's top-level heading (`* GadgetPy`, `* dotfiles`, ...). Create the project heading if it is missing.
- Anything else (a loose task, something to read, try or check later): `~/Documents/org/tasks.org`, as a child of `* Tasks to be reviewed`, appended at the end.
- Do not write to `claude-sessions.org`. It is generated and rewritten wholesale.

Before adding, search for an existing entry (`rg -n '<slug|issue number|title words>' ~/Documents/org/projects.org ~/Documents/work/org/work.org ~/Documents/org/tasks.org`). Update it instead of adding a duplicate.

## Slugs

Every projects.org and work.org entry for a PR or issue has a `:SLUG:`, the name of the piece of work. Sessions, `/resume-entry` and later automation find the entry by it.

- 2 to 5 lowercase words joined by hyphens, named after what the work does (`reject-duplicate-dates`). No issue or PR numbers: those live in `:ISSUE:` and `:PR:`.
- Unique across projects.org and work.org. Check with `rg -n ':SLUG: <slug>$' ~/Documents/org/projects.org ~/Documents/work/org/work.org`.
- It never changes, even when the issue becomes a PR or the heading title changes.
- A follow-up (a new issue or PR that comes out of this work) always gets its own entry with its own slug and `:PARENT: <parent slug>`. Do not fold it into the parent entry. Add a `Done:` bullet in the parent that names the follow-up slug.
- Name the session after the slug: suggest `/rename <slug>` when an entry is created or resumed.

## Decisions

Only a critical decision goes to Pablo (definition in `~/.claude/oss-contributions.md`). It goes in the entry's `Pending:` as one line, and `NEXT:` points at it:

- `- [ ] decide: <question> (recommended: <option>)`: Pablo ticks it to accept the recommended option, or adds `(chose: <option>)` before ticking.
- `- [ ] approve: <what> (sha256:<12 hex> draft <path>)`: a draft that waits for Pablo's OK. Add it with `track-entry <slug> approve <file> '<what>'`, which keeps the hash of the file. The file must be in `~/.local/state/pr-shepherd/drafts/<slug>/`. A `.md` file is posted as one PR comment; a `.json` file in the publish.json format (see `pr-shepherd`) is published as a whole.
- Saving the file with a ticked `decide:` or `approve:` line starts `pr-shepherd --decisions`. A ticked `approve:` line is posted by pr-shepherd itself, without a run, and only while the draft still has the hash in the line; a changed draft gets a new `approve:` line instead. A ticked `decide:` line starts a headless run with the choice as its trigger.
- A handled line becomes `- [X] decided [YYYY-MM-DD]: <question>: <option>` or `- [X] posted [YYYY-MM-DD]: <what>, <what went out>`. Only Pablo and pr-shepherd write these: track-entry refuses them, and ticks of these lines, in a headless run.

While any `decide:` or `approve:` line is open, nothing for that PR is pushed or posted: the push, the replies and the review re-request go out together.

## Keywords

- `projects.org` and `work.org` (`#+TODO: BACKLOG TODO ONGOING WAITING PAUSED | REVIEW DONE MERGED CANCELLED`): TODO not started, ONGOING in progress, WAITING blocked on someone else, PAUSED parked ("someday": the `p` view hides it, so use it instead of leaving a dead TODO). Finish as MERGED (PR merged or issue closed) or DONE (personal work), CANCELLED if dropped.
- `tasks.org` and `personal.org` (`#+SEQ_TODO: TODO ONGOING WAITING PAUSED | REVIEW DONE CANCELLED`): TODO or ONGOING, WAITING and PAUSED as above, finish as DONE, or CANCELLED if dropped. REVIEW is a done state that means "closed, but the close should be checked": use it when the evidence is not in front of you. The triage run below turns it into DONE or reopens it.

## Entry format

projects.org, for a PR or issue:

```org
** ONGOING [[https://github.com/O/R/pull/N][PR #N]] - Title :tag1:tag2:
:PROPERTIES:
:SLUG: short-kebab-name
:PR: https://github.com/O/R/pull/N
:BRANCH: fix/N-short-name
:SESSION: <session id>
:STATUS: draft PR open [YYYY-MM-DD], waiting on review
:END:
One or two sentences: what this is and where it stands.

Pending:
- [ ] step left to do
- [X] step finished since the entry was written

NEXT: one concrete next action.

*** Context
Background paragraph, one per line.

Next paragraph, after a blank line.

Done:
- [YYYY-MM-DD] what was checked, decided or done, with evidence (=command= or file:line)
```

projects.org layout (the file opens with `#+STARTUP: overview`): the entry's own body is only the summary, the `Pending:` checklist and the `NEXT:` line, so the entry reads at a glance. Everything else (background paragraphs, the dated `Done:` log, old next steps, findings) goes under the `*** Context` sub-heading, which stays folded. Context may hold its own `****` sections when it gets complex. Rules:
- `NEXT:` must stay in the entry's own body, above `*** Context`: the `p` view only reads the body up to the first sub-heading.
- Keep every checkbox in the entry's own body. An entry with a `[x/y]` cookie and a Context sub-heading needs `:COOKIE_DATA: checkbox` in its drawer, or the cookie counts child headings.
- Separate paragraphs and groups with one blank line. Each paragraph is one unwrapped line.
- New facts are appended at the end of Context's `Done:` log as dated bullets (the log is oldest first). When you update an entry, refresh the summary if it no longer says where things stand.
- `Context` sub-headings are excluded from refile targets (`ao/refile-target-p` in dotfiles `org-config.el`).

Use `[[url][Issue #N]]` and an `:ISSUE:` property for issues. A follow-up adds `:PARENT: <parent slug>` to the drawer. Personal work with no URL uses a plain `** STATE Title :tags:`. Bullets that reference issues use `[[url][#N]]`.

tasks.org:

```org
** TODO Short title                                                   :tag:
:PROPERTIES:
:CAPTURED: [YYYY-MM-DD Day HH:MM]
:URL: https://... (only if there is one)
:END:

One or two sentences: what this is and why it matters.

Done:
- fact with evidence

Pending:
- [ ] step left to do
NEXT: one concrete next action.
```

Body structure for tasks.org (projects.org uses the Context layout above): summary first, then the `Done:` bullets, then the `Pending:` checklist, then `NEXT:` as the last line. Leave out a group that would be empty. Each bullet is one unwrapped line with one fact or step. No paragraph runs longer than two sentences, and details go in bullets. When a pending step is finished, tick it (`[X]`) and do not delete it. When you update an entry whose body is still a wall of text, rewrite that entry's body into this structure, keeping every fact.

Get the timestamp with `date '+%Y-%m-%d %a %H:%M'`. Tags cannot contain hyphens.

## Rules

1. Verify before writing. For a PR or issue, run `gh pr view <N> --repo O/R --json state,mergedAt` or `gh issue view <N> --repo O/R --json state,closedAt` so the entry matches GitHub.
2. Set `:SESSION:` to `$CLAUDE_CODE_SESSION_ID` on meaningful progress.
3. Keep exactly one live next action: the last `NEXT:` line in the body. Replace the old `NEXT:` line instead of stacking new ones. Write it as an action Pablo can start cold ("check #963 for a reply, then ..."), not a summary of what happened.
4. Dates: if Pablo gives a date ("tomorrow", "Friday", "next week"), add a `SCHEDULED: <YYYY-MM-DD Day>` line right below the heading so it also shows in the daily agenda. A hard deadline uses `DEADLINE:`. No date given, no timestamp.
5. When work ends: flip the keyword (MERGED with `:STATUS: merged [YYYY-MM-DD]`, `closed [YYYY-MM-DD]` for an issue closed externally, DONE for personal work), and replace the `NEXT:` line with a `Done:` bullet that holds the closing evidence, so the entry leaves `p`. In projects.org that closing bullet goes in the Context `Done:` log, and the summary should say how it ended.
6. Body follows the structure above. Lines are unwrapped. Plain English, no em-dashes.
7. Edit the files with the Edit tool, except for state changes, which go through `track-entry` (below). Do not reformat or touch other entries.

## track-entry

`track-entry <slug> <op>` (in `~/.local/bin`) changes the state of the entry with that `:SLUG:`: `keyword`, `status`, `prop`, `next` (or `next --clear`), `pending`, `tick`, `decide`, `approve`, `decided`, `posted` and `done`; `show` prints the entry. Run it with no arguments for the list. It refuses a closed keyword while a box is open or a `NEXT:` line is left, keeps `NEXT:` above the first sub-heading, writes nothing while Emacs has unsaved changes in the file, and reverts the Emacs buffer after a write.

- pr-shepherd runs must use it: their Edit and Write tools are denied on the org files.
- Interactive sessions should also prefer it for state changes: keyword, `:STATUS:`, `NEXT:`, Pending boxes, decide lines and Done: bullets. Free-form edits remain fine for the summary and the Context prose, and for entries without a `:SLUG:`.

## Check

After writing, confirm the entry would show in `p`: it has an open keyword and a `NEXT:` line, e.g. `rg -n -A12 '<title words>' <file> | rg 'NEXT:'`. Tell Pablo the file and heading in one line.

## Triage REVIEW entries

Runs when Pablo asks ("triage review entries") and every night from `org-review-triage.timer`. This mode only proposes. It writes `~/Documents/org/review-triage.org` and nothing else. Do not edit `tasks.org` or `projects.org` here.

1. Collect every `REVIEW` entry in `~/Documents/org/tasks.org`.
2. For each one, test the claim in its body with a read-only check: `gh pr view` / `gh issue view` for a PR or issue, Grep in the repo for a code or config change, `claude mcp list` for MCP servers, `systemctl --user status` for units. Then pick one verdict:
   - DONE: the check confirms the claim, the body has an evidence line, and there is no `NEXT:` line.
   - REOPEN: the check fails or work is left. Propose `TODO` and write the `NEXT:` line.
   - UNSURE: no available check can test the claim. Say what Pablo should look at.
3. Hygiene sweep over open entries in `tasks.org` and `projects.org`:
   - open keyword with no `NEXT:` line (invisible in `p`). Skip entries under `* Reading list` and entries tagged `read` or `video`: they live in the `l` view and need no `NEXT:`.
   - something that looks like a secret (token, API key, password). Give heading and line number only, never copy the value.
   - two entries that look like the same work
4. Overwrite the report. Heading text in the report must not start with a TODO keyword, except the top entry:

```org
#+TITLE: REVIEW triage
* TODO Review triage [YYYY-MM-DD Day]
NEXT: read the proposals in review-triage.org and say which to apply ("apply review triage").
** <entry title> (tasks.org:<line>) -> DONE | REOPEN | UNSURE
One sentence: the claim and the verdict.
- Check: =<command>= showed <result>
- Change: <exact change: keyword, CLOSED stamp, Done: bullet, or the new NEXT: line>
- [ ] apply
- [ ] for UNSURE: what Pablo should look at
** Hygiene
*** Missing NEXT:
- tasks.org:<line> <heading>
*** Possible duplicates
- tasks.org:<line> and tasks.org:<line>: <why>
*** Possible secrets
- tasks.org:<line> <heading>
```

   DONE and REOPEN proposals end with the line `- [ ] apply`, exactly that text, so Pablo can approve one by ticking it. UNSURE proposals get no `apply` line, since there is no change to apply.

   One fact per bullet, no paragraphs. Leave out a hygiene group that has no findings. Collapse long lists of the same kind (for example many reading links with no `NEXT:`) into one bullet with a count and line numbers.

   If there are no REVIEW entries and no hygiene findings, write the top entry as `* DONE Review triage [date]` with no `NEXT:` line, so nothing shows in `p`.

## Apply triage proposals

A proposal is approved in one of two ways: Pablo says so in chat ("apply review triage", "apply the first two"), or he ticks its `- [ ] apply` line in `review-triage.org`. The second way is run by `org-agent-apply`, which starts this step on its own when he saves the report with a ticked `- [X] apply` line.

1. Apply only approved proposals. When started by `org-agent-apply`, those are exactly the proposals whose line reads `- [X] apply`. Leave every other proposal as it is.
2. Make each change with the Edit tool, at the line the proposal names, after checking that the heading there still matches. If it does not, skip the proposal and say so. DONE gets a `CLOSED: [YYYY-MM-DD Day HH:MM]` line under the heading and a bullet with the evidence in the entry's `Done:` group, which follows the summary (create the group there if it is missing), and the `NEXT:` line is removed. REOPEN gets the open keyword and the `NEXT:` line as the last line of the body.
3. In the report, change each applied proposal's line to `- [X] applied [YYYY-MM-DD]`, and a skipped one to `- [ ] apply (skipped: <reason>)`. This keeps a second run from applying anything twice.
4. When no `- [ ] apply` line is left, set the report's top entry to DONE and remove its `NEXT:` line.
5. End with one line of at most 120 characters that says what changed, for example `applied 2: Renew passport -> DONE, Bitaxe health -> TODO`. `org-agent-apply` shows this line as a desktop notification.
