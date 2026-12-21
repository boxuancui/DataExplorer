# Real-agent evaluation harness

Gives a real coding agent (Claude Code in print mode, `claude -p`) a plain request about a dataset, lets it follow the DataExplorer skill end to end, and records what happened so a person can grade it against `checklist.md`.

Runs use your own Claude Code login, never an API key, so they count against your subscription's usage limits (a run is many turns).

## Modes

**Local (default).** R is on this machine, DataExplorer is not in the agent's library.
The agent works in a fresh temporary folder with `R_LIBS_USER` set to an empty temporary library and `R_PROFILE_USER` set to a copy of `Rprofile.site` pointing at a local CRAN-like repo holding the release candidate (version 1.0.0). Your own libraries are never written to; the run checks this and records it in `meta.txt`.
Permissions are `dontAsk` plus an allow-list: `Rscript`, `R`, file tools and the `dataexplorer:dataexplorer` skill. Nothing else runs.

**Fresh (`--fresh`).** A Docker container with no R at all, to test the install steps. The container is the sandbox, so Claude Code runs with `bypassPermissions` as a non-root user. `--cran` (fresh only) leaves the local repo out of `Rprofile.site`, for the run after release.

## One-time steps for fresh mode

1. Start Docker Desktop.
2. Run `claude setup-token` and copy the token it prints.
3. In your own shell: `export CLAUDE_CODE_OAUTH_TOKEN=...`. `run.sh` passes it to Docker by name only. It is never written to disk, the image or the output.

## Commands

```
dev/agent-eval/run.sh dev/agent-eval/prompts/iris.txt            # smoke test, local
dev/agent-eval/run.sh dev/agent-eval/prompts/flights.txt         # local
dev/agent-eval/run.sh dev/agent-eval/prompts/flights.txt --fresh # Docker, no R
dev/agent-eval/run.sh dev/agent-eval/prompts/flights.txt --fresh --cran
```

Needs `claude`, `jq`, R (to build the repo) and, for fresh mode, Docker. The repo is rebuilt from the working tree on every run.

## The install question

The instructions have the agent ask once before installing anything. In print mode nobody answers, so after a run that ended without error and wrote no `.html` file, `run.sh` resumes the session with "Yes, go ahead." (at most 3 times). Every stream goes into the one `transcript.jsonl`, and `user_replies` in `meta.txt` counts the replies.

## Output

`dev/agent-eval/out/<prompt>-<timestamp>/` (git-ignored):

- `transcript.jsonl`: every stream event
- `files/`: everything the agent made, including the HTML report
- `meta.txt`: Claude Code version, model, plugins, DataExplorer version installed, wall seconds, turns, user replies, whether the skill was invoked, permission denials, result, cost as reported (informational), mode, prompt
- `checklist.md`: a copy to fill in

## Grading

Open `checklist.md` in the output folder. Read the agent's questions and commands in `transcript.jsonl` (for example `jq -r 'select(.type=="assistant") | .message.content[]? | select(.type=="text" or .type=="tool_use")' transcript.jsonl`), open the HTML in `files/`, and mark each of the six items pass or fail with notes. For a case study, compare the report with that study's expected findings.
