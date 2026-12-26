#!/usr/bin/env bash
# Update Claude Code plugins and the standalone skills in ~/.claude/skills.
# Run `brew upgrade` first: the hypa and herdr skills come from their binaries.

set -uo pipefail

failed=0

# refresh_skill <name> <command...>: write the command's output to the skill file.
refresh_skill() {
	local name=$1 file="$HOME/.claude/skills/$1/SKILL.md" content
	shift
	# Check the output first, so a failed command never replaces a good skill file.
	if ! content=$("$@") || [[ $content != "---"$'\n'"name: $name"$'\n'* ]]; then
		echo "$name: '$*' did not print a skill, file left as is" >&2
		failed=1
	elif [ -f "$file" ] && [ "$content" = "$(cat "$file")" ]; then
		echo "$name is already up to date"
	elif mkdir -p "$(dirname "$file")" && printf '%s\n' "$content" >"$file"; then
		echo "$name updated"
	else
		echo "$name: could not write $file" >&2
		failed=1
	fi
}

claude plugin marketplace update || failed=1

# Built-in plugins update with Claude Code itself.
plugins=$(claude plugin list --json |
	jq -r '.[] | select(.scope == "user" and (.id | endswith("@builtin") | not)) | .id') ||
	{ echo "could not list the installed plugins" >&2; exit 1; }
for plugin in $plugins; do
	claude plugin update --scope user "$plugin" || failed=1
done

# `hypa init` also rewrites settings.json and CLAUDE.md, so run it in a temp home
# and take only the skills.
tmp=$(mktemp -d) || exit 1
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/.claude"
HOME=$tmp hypa init --global --agent claude --skip-mcp-import >/dev/null || failed=1
for skill in hypa hypa-runtime; do
	refresh_skill "$skill" cat "$tmp/.claude/skills/$skill/SKILL.md"
done

refresh_skill herdr herdr --skill

[ "$failed" -eq 0 ] || { echo "some updates failed, see above" >&2; exit 1; }
echo "Done. Restart Claude Code to apply."
