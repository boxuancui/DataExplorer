# Real-agent evaluation harness

Gives a real coding agent (Claude Code in print mode, `claude -p`) a plain request about a dataset, lets it follow the DataExplorer skill end to end, and records what happened so a person can grade it against `checklist.md`.

Runs use your own Claude Code login, never an API key, so they count against your subscription's usage limits (a run is many turns).

## Modes

**Local (default).** R is on this machine, DataExplorer is not in the agent's library.
The agent works in a fresh temporary folder with `R_LIBS_USER` set to an empty temporary library and `R_PROFILE_USER` set to a generated copy of `Rprofile.site`. That file points at a local CRAN-like repo holding the release candidate (version 1.0.0) and wraps `install.packages()` so the local repo is always searched too (CRAN stays in the list; `repos = NULL` installs are left alone; on macOS the repo also serves a binary build, because R otherwise prefers CRAN's older binary), even though the published instructions name the CRAN URL. The highest version wins, so DataExplorer comes from the local repo and its dependencies from CRAN. Your own libraries are never written to; the run checks this and records it in `meta.txt`.

Permissions use Claude Code's OS sandbox instead of an allow-list. `run.sh` writes `eval-settings.json` into the output folder: sandbox on, no unsandboxed commands, writes only to the working folder, `$TMPDIR` and the temporary library, network only to `cloud.r-project.org`, `~/.ssh` unreadable, hooks off. Claude Code runs with `--permission-mode dontAsk`, plus allow rules for `Rscript`, `Write` and `Edit` (dontAsk alone refuses package installs and file writes; the sandbox and `--restricted` still confine them).

Isolation from your setup: `--restricted` loads only `--settings`, so your user settings, plugins and hooks stay out. `CLAUDE_CODE_DISABLE_CLAUDE_MDS=1` and `CLAUDE_CODE_DISABLE_AUTO_MEMORY=1` keep your CLAUDE.md files and memory out, and `--strict-mcp-config` with an empty config drops MCP servers. Claude Code's built-in `cc-plugin-*` plugins still load (one is required by an org policy). `run.sh` prints `plugin list` before the run and aborts before any model call if any other plugin is enabled or loaded; it also marks the run invalid in `meta.txt` if one shows up in the init event.

**Fresh (`--fresh`).** A Docker container with no R at all, to test the install steps. The container is the sandbox, so Claude Code runs with `bypassPermissions` as a non-root user. `--cran` (fresh only) leaves the local repo out of `Rprofile.site`, for the run after release.

## One-time steps for fresh mode

1. Start Docker Desktop.
2. Run `claude setup-token` and copy the token it prints.
3. In your own shell: `export CLAUDE_CODE_OAUTH_TOKEN=...`. `run.sh` passes it to Docker by name only. It is never written to disk, the image or the output: the container sets `CLAUDE_CODE_SUBPROCESS_ENV_SCRUB=1` (documented to strip credentials from Bash subprocesses), local runs unset the variable, and after every run `run.sh` redacts the token value from the recorded files if it finds it (and warns).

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
