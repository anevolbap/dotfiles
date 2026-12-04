---
description: Address review feedback on one of my open PRs, from fetch to posted reply
argument-hint: <PR number, or review/comment URL>
---
# Address PR Review

Handle review feedback on one of my PRs. Read `~/.claude/oss-contributions.md` first.

In a pr-shepherd run, its prompt wins: read the review from `input.md` in the drafts folder it names (gh does not work there), and push or post nothing: list it in `publish.json` in that folder instead of step 9.

Steps:
1. Fetch narrowly. Never dump full JSON (user objects and links waste context).
   - Review body: `gh api repos/<o>/<r>/pulls/<N>/reviews/<ID> --jq '{user: .user.login, state, body}'`. Without a review ID, list them with `--jq '.[] | {id, user: .user.login, state}'`.
   - Inline comments: `gh api repos/<o>/<r>/pulls/<N>/comments --paginate --jq '.[] | {id, path, line, user: .user.login, body}'`.
   - Timeline: `gh pr view <N> --repo <o>/<r> --json comments,reviews,commits --jq '{c: [.comments[].author.login], r: [.reviews[] | {a: .author.login, s: .state}], head: .commits[-1].oid[0:8]}'`.
   - Checklist: list every point (review body, each inline comment, each top-level comment) on one line with an action: fix, push back, or ask. Address every point marked fix. Never drop a point without saying so.
2. Tracker: the entry can be in either tracker file (see the `track` skill). Find its `:SLUG:` with `rg -n -A6 'github.com/<o>/<r>/pull/<N>\]' ~/Documents/org/projects.org ~/Documents/work/org/work.org`, then print only that entry with `track-entry <slug> show`. Read the NEXT line and any decision that says what to stay out of.
3. Worktree: if `git worktree list` shows the PR branch, enter it with `EnterWorktree` and `path`. If that worktree has uncommitted changes, another session may own it: report `git -C <path> status --short` and `git -C <path> log -1 --format=%cr` and ask. Otherwise create one. Confirm `git branch --show-current` and that `python -c 'import pkg; print(pkg.__file__)'` points at the worktree.
4. Decide whether to plan:
   - The reviewer gave tested code or a clear design choice, and I already asked for it: implement directly.
   - Open design choice, or the change grows past the PR's scope: write a short plan with the options and stop.
5. Before editing, record behavior: a small script under `$CLAUDE_JOB_DIR/tmp` or `~/tmp` that prints the result for every affected input (for example an operator or argument matrix). Run it before and after, then `diff`. Every changed row must be either intended or reported.
6. Tests: add tests for each changed row. Swap the old file back in (`cp` to tmp, `git checkout HEAD -- <file>`, run, `cp` back) and show the new tests fail. Then run the full test file with no `-k` filter, plus `pre-commit run --files`. If you pipe test output (`| tail`), run with `set -o pipefail` so a failure is not hidden.
7. Commit with plain, separate git commands. In a worktree session, run every git and gh command on its own, never chained with `&&`, `;` or `cd` (the worktree guard rejects them). One commit per reviewer point. Conventional commits, no AI attribution.
8. Decide whether this needs me. It does only for a critical decision (rules in `~/.claude/oss-contributions.md`): a design choice with real tradeoffs, a scope change, pushing back on or disagreeing with the reviewer, a new issue, or a claim no command can check. If so, add `- [ ] decide: <question> (recommended: <option>)` to the entry, show me the step 1 checklist and the drafts, and stop: nothing is pushed or posted for this PR until I decide. Otherwise go to step 9 without asking. Before posting any text, check every factual claim with a command, review it against the style rules, and check the timeline; show the checklist and the posted links in the final report.
9. Publish (after approval, or directly when step 8 found nothing for me):
   1. Recheck the timeline (step 1) so nothing is duplicated.
   2. Push to the repository that holds the PR head: `gh pr view <N> --json headRepositoryOwner,headRefName`. If that owner is mine, `git push <remote-for-that-owner> <branch>`. If not (for example a branch on upstream), stop and give me the push command. Never push the branch to another remote as a workaround.
   3. Title/body with `gh api -X PATCH repos/<o>/<r>/pulls/<N> -f title=... -F body=@file` (`gh pr edit` fails on the Projects classic deprecation).
   4. Replies: answer each inline thread with `gh api repos/<o>/<r>/pulls/<N>/comments/<ID>/replies -F body=@file` ("Done in <sha>." when that says it all), and points from the review body with one conversation comment, `gh api repos/<o>/<r>/issues/<N>/comments -F body=@file`. `claude-publish-guard` lets these through on my own PRs.
   5. Re-request review from each reviewer who already reviewed: `gh api -X POST repos/<o>/<r>/pulls/<N>/requested_reviewers -f 'reviewers[]=<login>'`.
   6. Update the tracker entry: heading title, STATUS, SESSION, and one NEXT line (usually: check CI with `gh pr checks <N>`, then wait for re-review).
