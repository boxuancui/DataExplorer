#!/usr/bin/env bash
# Real-agent evaluation harness: gives Claude Code (print mode) a plain request
# about a dataset and records what happened. See README.md.
#
#   run.sh <prompt-file> [--fresh] [--cran]
#
# Output goes to dev/agent-eval/out/<prompt>-<timestamp>/.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd "$here/../.." && pwd)"

fresh=0
cran=0
prompt_file=""
for a in "$@"; do
	case "$a" in
		--fresh) fresh=1 ;;
		--cran) cran=1 ;;
		-*) echo "Unknown option: $a" >&2; exit 2 ;;
		*) prompt_file="$a" ;;
	esac
done
if [ -z "$prompt_file" ] || [ ! -f "$prompt_file" ]; then
	echo "Usage: run.sh <prompt-file> [--fresh] [--cran]" >&2
	exit 2
fi
if [ "$cran" = 1 ] && [ "$fresh" = 0 ]; then
	echo "--cran only makes sense with --fresh (local mode has no CRAN-only setup)." >&2
	exit 2
fi
prompt_file="$(cd "$(dirname "$prompt_file")" && pwd)/$(basename "$prompt_file")"
prompt="$(cat "$prompt_file")"
name="$(basename "$prompt_file" .txt)"
stamp="$(date +%Y%m%d-%H%M%S)"
out="$here/out/$name-$stamp"
mkdir -p "$out/files"
transcript="$out/transcript.jsonl"
: > "$transcript"

max_replies=3
claude_version="$(claude --version 2>/dev/null | head -1)"
mode="local"
[ "$fresh" = 1 ] && mode="fresh"
[ "$cran" = 1 ] && mode="fresh --cran"

if [ "$fresh" = 1 ]; then
	if [ -z "${CLAUDE_CODE_OAUTH_TOKEN:-}" ]; then
		echo "CLAUDE_CODE_OAUTH_TOKEN is not set. Run 'claude setup-token' once, then" >&2
		echo "export CLAUDE_CODE_OAUTH_TOKEN=... in your own shell (see README.md)." >&2
		exit 1
	fi
	if ! docker info >/dev/null 2>&1; then
		echo "Docker is not running. Start Docker Desktop and retry." >&2
		exit 1
	fi
fi

base="$(mktemp -d)"
work="$base/work"
lib="$base/lib"
mkdir -p "$work" "$lib"
container=""
cleanup() {
	[ -n "$container" ] && docker rm -f "$container" >/dev/null 2>&1
	rm -rf "$base"
}
trap cleanup EXIT

# Local CRAN-like repo with the release candidate (version 1.0.0), rebuilt for
# every run so it always matches the working tree.
Rscript "$here/make-repo.R" "$repo_root" "$base" || { echo "make-repo.R failed" >&2; exit 1; }

# Rprofile.site: the local repo is first, CRAN second (--cran drops the local one).
make_rprofile() { # $1 = repo path as the agent sees it, $2 = output file
	if [ "$cran" = 1 ]; then
		echo 'options(repos = c(CRAN = "https://cloud.r-project.org"))' > "$2"
	else
		sed "s|@REPO@|$1|" "$here/Rprofile.site" > "$2"
	fi
}

ver_in() { # DataExplorer version visible under the given env, or "none"
	"$@" Rscript -e 'cat(tryCatch(as.character(packageVersion("DataExplorer")), error = function(e) "none"))' 2>/dev/null
}
# Where a DataExplorer lives outside the temp library: "<path> <version> <mtime of DESCRIPTION>"
snapshot_outside() {
	"$@" Rscript -e 'for (p in .libPaths()[-1]) { d <- file.path(p, "DataExplorer", "DESCRIPTION"); if (file.exists(d)) cat(d, read.dcf(d, "Version")[1], format(file.mtime(d), "%Y-%m-%dT%H:%M:%S"), "\n") }' 2>/dev/null
}

if [ "$fresh" = 0 ]; then
	make_rprofile "$base/repo" "$base/Rprofile.site"
	envvars=(R_LIBS_USER="$lib" R_PROFILE_USER="$base/Rprofile.site")
	first_lib="$(env "${envvars[@]}" Rscript -e 'cat(.libPaths()[1])' 2>/dev/null)"
	real_lib="$(cd "$lib" && pwd -P)"
	first_real="$(cd "$first_lib" 2>/dev/null && pwd -P)"
	if [ "$first_real" != "$real_lib" ]; then
		echo "Isolation check failed: .libPaths()[1] is '$first_lib', expected '$lib'." >&2
		exit 1
	fi
	# The OS sandbox replaces an allow-list: Bash runs unprompted but confined to
	# the working folder, the temp library and one network host. Install commands
	# are not auto-approved by the sandbox alone under dontAsk, hence the Rscript rule; file tools are confined to the working folder by --restricted.
	settings="$out/eval-settings.json"
	jq -n --arg lib "$real_lib" '{
		sandbox: {enabled: true, autoAllowBashIfSandboxed: true,
			allowUnsandboxedCommands: false, failIfUnavailable: true,
			filesystem: {allowWrite: [$lib]},
			network: {allowedDomains: ["cloud.r-project.org"], strictAllowlist: true}},
		permissions: {allow: ["Bash(Rscript *)", "Write", "Edit"], deny: ["Read(~/.ssh/**)"]},
		disableAllHooks: true}' > "$settings"
	# --restricted loads only --settings (no user settings, plugins or hooks).
	iso_flags=(--restricted --tools "Bash,Read,Glob,Grep,Edit,Write,Skill"
		--settings "$settings" --plugin-dir "$repo_root"
		--strict-mcp-config --mcp-config '{"mcpServers":{}}')
	export CLAUDE_CODE_DISABLE_CLAUDE_MDS=1 CLAUDE_CODE_DISABLE_AUTO_MEMORY=1 CLAUDE_CODE_SUBPROCESS_ENV_SCRUB=1
	# Non-model check that only dataexplorer is loaded.
	claude --restricted --settings "$settings" --plugin-dir "$repo_root" plugin list </dev/null > "$out/plugin-list.txt" 2>&1
	listed=$?
	cat "$out/plugin-list.txt"
	if [ "$listed" != 0 ]; then
		echo "Aborting before any model call: claude plugin list failed (exit status $listed)." >&2
		exit 1
	fi
	# Gate: abort before any model call if a plugin other than dataexplorer and the
	# built-in cc-plugin-* is loaded or enabled (disabled ones are fine).
	bad="$(awk '/❯/ {name=$2} /Status:/ && (/loaded/ || /enabled/) && !/disabled/ && name !~ /^dataexplorer@/ && name !~ /^cc-plugin-/ {print name}' "$out/plugin-list.txt" | paste -sd, -)"
	if [ -n "$bad" ]; then
		echo "Aborting before any model call: unexpected plugins are active ($bad)." >&2
		exit 1
	fi
	preexisting_version="$(ver_in env "${envvars[@]}")"
	outside_before="$(snapshot_outside env "${envvars[@]}")"
	echo "Isolation ok: .libPaths()[1] = $first_lib; DataExplorer already visible: $preexisting_version"
else
	make_rprofile "/eval/repo" "$base/Rprofile.site"
	preexisting_version="none (fresh container has no R)"
	outside_before=""
	image="dataexplorer-agent-eval"
	docker build -q -t "$image" "$here" >/dev/null || { echo "docker build failed" >&2; exit 1; }
	container="$(docker run -d --rm -e CLAUDE_CODE_OAUTH_TOKEN \
		-e R_PROFILE_USER=/eval/Rprofile.site \
		-e CLAUDE_CODE_SUBPROCESS_ENV_SCRUB=1 \
		-v "$base/repo:/eval/repo:ro" \
		-v "$base/Rprofile.site:/eval/Rprofile.site:ro" \
		-v "$repo_root:/eval/plugin:ro" \
		-v "$out/files:/home/agent/work" \
		-w /home/agent/work \
		"$image" sleep infinity)" || { echo "docker run failed" >&2; exit 1; }
fi

# One claude invocation. $1 = prompt; extra args after it. Prints events to stdout.
run_claude() {
	local p="$1"; shift
	if [ "$fresh" = 1 ]; then
		docker exec -e CLAUDE_CODE_OAUTH_TOKEN "$container" claude -p "$p" \
			--plugin-dir /eval/plugin --output-format stream-json --verbose \
			--permission-mode bypassPermissions --max-turns 60 "$@"
	else
		(cd "$work" && env -u CLAUDECODE -u CLAUDE_CODE_CHILD_SESSION \
			-u ANTHROPIC_API_KEY -u ANTHROPIC_AUTH_TOKEN -u CLAUDE_CODE_OAUTH_TOKEN "${envvars[@]}" \
			claude "${iso_flags[@]}" -p "$p" \
			--output-format stream-json --verbose \
			--permission-mode dontAsk --max-turns 60 "$@" </dev/null)
	fi
}
files_dir() { if [ "$fresh" = 1 ]; then echo "$out/files"; else echo "$work"; fi; }
has_html() { [ -n "$(find "$(files_dir)" -name '*.html' -print -quit 2>/dev/null)" ]; }

start=$SECONDS
replies=0
session=""
this_prompt="$prompt"
while :; do
	chunk="$base/chunk.jsonl"
	if [ -n "$session" ]; then
		run_claude "$this_prompt" --resume "$session" > "$chunk" 2>"$base/stderr.txt"
	else
		run_claude "$this_prompt" > "$chunk" 2>"$base/stderr.txt"
	fi
	cat "$chunk" >> "$transcript"
	[ -s "$base/stderr.txt" ] && cp "$base/stderr.txt" "$out/stderr.txt"
	result="$(jq -c 'select(.type=="result")' "$chunk" | tail -1)"
	[ -z "$result" ] && break
	session="$(jq -r '.session_id' <<<"$result")"
	is_error="$(jq -r '.is_error' <<<"$result")"
	subtype="$(jq -r '.subtype' <<<"$result")"
	# Simulate the user answering the one install question.
	if [ "$is_error" = "false" ] && [ "$subtype" = "success" ] && ! has_html \
		&& [ "$replies" -lt "$max_replies" ]; then
		replies=$((replies + 1))
		this_prompt="Yes, go ahead."
		continue
	fi
	break
done
wall=$((SECONDS - start))

# Copy what the agent made (local mode; fresh mode wrote straight into files/).
[ "$fresh" = 0 ] && cp -R "$work"/. "$out/files/"

# ---- meta.txt ----
init="$(jq -c 'select(.type=="system" and .subtype=="init")' "$transcript" | head -1)"
model="$(jq -r '.model // "unknown"' <<<"$init" 2>/dev/null)"
plugins="$(jq -r '[.plugins[]? | .name] | join(",")' <<<"$init" 2>/dev/null)"
# Built-in cc-plugin-* plugins (some required by the org) always load; anything else is the maintainer's setup leaking in.
extra="$(tr ',' '\n' <<<"$plugins" | grep -v '^dataexplorer$' | grep -v '^cc-plugin-' | paste -sd, -)"
if [ -n "$extra" ]; then
	echo "WARNING: unexpected plugins loaded ($extra): this run is invalid." >&2
	plugins="$plugins (INVALID RUN: unexpected $extra)"
fi
results="$(jq -c 'select(.type=="result")' "$transcript")"
num_turns="$(jq -s 'map(.num_turns // 0) | add // 0' <<<"$results")"
cost="$(jq -s 'map(.total_cost_usd // 0) | add // 0' <<<"$results")"
last_subtype="$(jq -rs 'last | .subtype // "no result"' <<<"$results")"
denials="$(jq -rs '[.[].permission_denials[]? | .tool_name] | group_by(.) | map("\(.[0]):\(length)") | join(",")' <<<"$results")"
[ -z "$denials" ] && denials="none"
if [ -n "$(jq -c 'select(.type=="assistant") | .message.content[]? | select(.type=="tool_use" and .name=="Skill" and ((.input.skill // "") | test("dataexplorer")))' "$transcript" | head -1)" ]; then
	skill=yes
else
	skill=no
fi

if [ "$fresh" = 0 ]; then
	de_version="$(env R_LIBS_USER="$lib" Rscript -e 'cat(tryCatch(as.character(packageVersion("DataExplorer", lib.loc = Sys.getenv("R_LIBS_USER"))), error = function(e) "not installed"))' 2>/dev/null)"
	outside_after="$(snapshot_outside env "${envvars[@]}")"
	if [ "$outside_before" = "$outside_after" ]; then unchanged=yes; else unchanged="NO (before: $outside_before / after: $outside_after)"; fi
else
	de_version="$(grep -ho 'DataExplorer_[0-9.]*\|DataExplorer.*version [0-9.]*' "$transcript" | head -1)"
	[ -z "$de_version" ] && de_version="unknown (fresh mode; see transcript)"
	unchanged="n/a"
fi

{
	echo "claude_version=$claude_version"
	echo "model=$model"
	echo "plugins=$plugins"
	echo "dataexplorer_version=$de_version"
	echo "wall_seconds=$wall"
	echo "num_turns=$num_turns"
	echo "user_replies=$replies"
	echo "skill_invoked=$skill"
	echo "permission_denials=$denials"
	echo "result_subtype=$last_subtype"
	echo "total_cost_usd=$cost"
	echo "mode=$mode"
	echo "prompt=$prompt"
	echo "dataexplorer_visible_before_run=$preexisting_version"
	echo "maintainer_dataexplorer_unchanged=$unchanged"
} > "$out/meta.txt"

# Redact the OAuth token, if run.sh's own environment has one, from everything
# recorded (text files only). Never prints the value.
if [ -n "${CLAUDE_CODE_OAUTH_TOKEN:-}" ]; then
	hits="$(grep -rlIF -- "$CLAUDE_CODE_OAUTH_TOKEN" "$out" 2>/dev/null)"
	if [ -n "$hits" ]; then
		while IFS= read -r f; do
			TOKEN_TO_REDACT="$CLAUDE_CODE_OAUTH_TOKEN" perl -pi -e 's/\Q$ENV{TOKEN_TO_REDACT}\E/[REDACTED]/g' "$f"
		done <<<"$hits"
		echo "WARNING: the OAuth token appeared in the recorded output and was redacted ($(wc -l <<<"$hits" | tr -d ' ') file(s)). Consider rotating it." >&2
		echo "token_redacted=yes" >> "$out/meta.txt"
	fi
fi

cp "$here/checklist.md" "$out/checklist.md"
echo "Done in ${wall}s. Output: $out"
cat "$out/meta.txt"
