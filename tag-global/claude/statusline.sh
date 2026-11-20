#!/bin/bash
# Claude Code statusline: caveman + ponytail badges, run straight from the installed plugins.
# The plugin cache path has the version in it, so pick the newest one at run time.
newest() { ls -d $1 2>/dev/null | sort -V | tail -1; }

input=""
[ -t 0 ] || input=$(cat)

caveman=$(newest "$HOME/.claude/plugins/cache/caveman/caveman/*/src/hooks/caveman-statusline.sh")
ponytail=$(newest "$HOME/.claude/plugins/cache/ponytail/ponytail/*/hooks/ponytail-statusline.sh")

# caveman reads the session JSON on stdin to find this session's mode
[ -n "$caveman" ] && printf '%s' "$input" | bash "$caveman"
printf ' '
[ -n "$ponytail" ] && bash "$ponytail" </dev/null
exit 0
