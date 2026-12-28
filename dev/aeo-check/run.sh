#!/usr/bin/env bash
# Answer-engine check: asks Claude Code (print mode) the questions in prompts.txt
# twice each, with no tools (what the model learned in training) and with only
# WebSearch (what it finds at answer time), and records whether the answers
# mention DataExplorer. See README.md.
#
#   run.sh [--only N]      # --only N runs just question number N (1-based)
#
# Output: ~/dev/DataExplorer-notes/aeo/<date-time>/aeo.csv and one raw answer
# (stream-json) per question and mode. Override the folder with AEO_OUT.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
only=""
if [ "${1:-}" = "--only" ]; then only="${2:-}"; fi

# The time is in the folder's name, so that a second run on a day keeps the first
stamp="$(date +%Y-%m-%d)"
out="${AEO_OUT:-$HOME/dev/DataExplorer-notes/aeo/$(date +%Y-%m-%d-%H%M%S)}"
csv="$out/aeo.csv"
if [ -e "$csv" ]; then
	echo "Aborting: $csv exists. Name another folder in AEO_OUT." >&2
	exit 1
fi
mkdir -p "$out/raw"

base="$(mktemp -d)"
trap 'rm -rf "$base"' EXIT

# Settings for each mode. Hooks are off in both. Search mode allows WebSearch and
# nothing else; dontAsk denies anything that would need a prompt.
echo '{"disableAllHooks": true}' > "$base/none.json"
echo '{"disableAllHooks": true, "permissions": {"allow": ["WebSearch"]}}' > "$base/search.json"

# Isolation: no CLAUDE.md files, no auto memory, no MCP servers, no user, project
# or local settings (--restricted), no plugins other than the built-in cc-plugin-*.
export CLAUDE_CODE_DISABLE_CLAUDE_MDS=1 CLAUDE_CODE_DISABLE_AUTO_MEMORY=1
common=(--restricted --strict-mcp-config --mcp-config '{"mcpServers":{}}')

# Gate: abort before any model call if another plugin is loaded or enabled.
(cd "$base" && claude "${common[@]}" --settings "$base/none.json" plugin list </dev/null) > "$base/plugin-list.txt" 2>&1
listed=$?
cat "$base/plugin-list.txt"
if [ "$listed" != 0 ]; then
	echo "Aborting before any model call: claude plugin list failed (exit status $listed)." >&2
	exit 1
fi
bad="$(awk '/❯/ {name=$2} /Status:/ && (/loaded/ || /enabled/) && !/disabled/ && name !~ /^cc-plugin-/ {print name}' "$base/plugin-list.txt" | paste -sd, -)"
if [ -n "$bad" ]; then
	echo "Aborting before any model call: unexpected plugins are active ($bad)." >&2
	exit 1
fi

run_claude() { # $1 = mode, $2 = prompt; stream-json on stdout
	local mode="$1" p="$2" work
	# The model decides on its own whether to search; this mode measures what search
	# finds, so it is told to search (the question itself stays neutral).
	[ "$mode" = "search" ] && p="$p Search the web before answering."
	work="$(mktemp -d "$base/work.XXXXXX")"
	local flags=("${common[@]}")
	if [ "$mode" = "no-tools" ]; then
		flags+=(--tools "" --settings "$base/none.json")
	else
		flags+=(--tools "WebSearch" --settings "$base/search.json")
	fi
	(cd "$work" && env -u CLAUDECODE -u CLAUDE_CODE_CHILD_SESSION \
		-u ANTHROPIC_API_KEY -u ANTHROPIC_AUTH_TOKEN \
		claude "${flags[@]}" -p "$p" --output-format stream-json --verbose \
		--permission-mode dontAsk --max-turns 15 </dev/null)
}

csv_field() { printf '"%s"' "${1//\"/\"\"}"; }

echo 'date,model,claude_version,prompt,mode,mentions_dataexplorer,first_package,all_packages,result_subtype,tools_in_init,web_searches,raw_file' > "$csv"
claude_version="$(claude --version 2>/dev/null | head -1)"
n=0
while IFS= read -r prompt || [ -n "$prompt" ]; do
	[ -z "$prompt" ] && continue
	n=$((n + 1))
	if [ -n "$only" ] && [ "$only" != "$n" ]; then continue; fi
	for mode in no-tools search; do
		raw="raw/$(printf '%02d' "$n")-$mode.jsonl"
		run_claude "$mode" "$prompt" > "$out/$raw" 2> "$base/stderr.txt"
		[ -s "$base/stderr.txt" ] && cp "$base/stderr.txt" "$out/${raw%.jsonl}.stderr.txt"
		init="$(jq -c 'select(.type=="system" and .subtype=="init")' "$out/$raw" | head -1)"
		model="$(jq -r '.model // "unknown"' <<<"$init" 2>/dev/null)"
		tools="$(jq -r '[.tools[]?] | join(" ")' <<<"$init" 2>/dev/null)"
		searches="$(jq -s '[.[] | select(.type=="assistant") | .message.content[]? | select(.type=="tool_use" and .name=="WebSearch")] | length' "$out/$raw")"
		extra="$(jq -r '[.plugins[]? | .name | select(startswith("cc-plugin-") | not)] | join(",")' <<<"$init" 2>/dev/null)"
		[ -n "$extra" ] && echo "WARNING: unexpected plugins loaded ($extra): question $n is invalid." >&2
		result="$(jq -c 'select(.type=="result")' "$out/$raw" | tail -1)"
		subtype="$(jq -r '.subtype // "no result"' <<<"${result:-null}")"
		# The final answer; with search, the text the model wrote after its searches.
		answer="$(jq -r '.result // empty' <<<"$result")"
		printf '%s\n' "$answer" > "$out/${raw%.jsonl}.txt"
		IFS=$'\t' read -r mentions first all < <(printf '%s' "$answer" | python3 -I "$here/detect.py" "$prompt")
		{
			printf '%s,%s,%s,' "$stamp" "$(csv_field "$model")" "$(csv_field "$claude_version")"
			printf '%s,%s,%s,%s,%s,%s,%s,%s,%s\n' "$(csv_field "$prompt")" "$mode" "${mentions:-no}" \
				"$(csv_field "${first:-}")" "$(csv_field "${all:-}")" "$subtype" "$(csv_field "$tools")" "$searches" "$raw"
		} >> "$csv"
		echo "[$n/$mode] dataexplorer=${mentions:-no} first=${first:-} ($subtype)"
	done
done < "$here/prompts.txt"
echo "Done. $csv"
