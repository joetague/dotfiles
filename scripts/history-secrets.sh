#!/usr/bin/env bash
# Find (and optionally delete) shell-history lines that look like they contain secrets.
#
#   history-secrets.sh                  list matches with long tokens masked (safe to share)
#   history-secrets.sh --show           list matches unmasked (terminal only)
#   history-secrets.sh --delete 12,40   delete those line numbers, keeping a private backup
#
# Defaults to $HISTFILE, else ~/.local/state/zsh/history; pass a path as the last argument
# to check another file. Works with macOS's bash 3.2.
set -euo pipefail

PATTERN='(api[_-]?key|token|secret|passw(or)?d|bearer|ghp_|github_pat_|sk-[A-Za-z0-9]{10}|dapi[0-9a-f]{8}|AKIA[0-9A-Z]{16}|xox[abp]-)'
# Any run of 16+ key-like characters is treated as a possible secret when masking.
MASK='s/[A-Za-z0-9_\/+.-]{16,}/[HIDDEN]/g'

usage() {
    sed -n '2,9s/^# \{0,1\}//p' "$0"
    exit "${1:-0}"
}

mode=list
lines=""
while [ $# -gt 0 ]; do
    case "$1" in
        --show) mode=show; shift ;;
        --delete)
            mode=delete
            [ $# -ge 2 ] || usage 1
            lines="$2"; shift 2 ;;
        -h|--help) usage 0 ;;
        -*) echo "Unknown option: $1" >&2; usage 1 ;;
        *) break ;;
    esac
done

file="${1:-${HISTFILE:-${XDG_STATE_HOME:-$HOME/.local/state}/zsh/history}}"
[ -f "$file" ] || { echo "No history file at $file" >&2; exit 1; }

matches() { grep -anEi "$PATTERN" "$file" || true; }

case "$mode" in
    list)
        out=$(matches)
        if [ -z "$out" ]; then
            echo "No matching lines in $file"
            exit 0
        fi
        printf '%s\n' "$out" | sed -E "$MASK"
        echo
        echo "$(printf '%s\n' "$out" | wc -l | tr -d ' ') matching line(s) in $file (long values masked)."
        echo "Review with --show in a terminal; remove with --delete <line,line,...>."
        ;;
    show)
        # Refuse to print real secrets into a pipe, file or agent transcript.
        if [ ! -t 1 ]; then
            echo "--show only prints to a terminal; run it directly, not piped or captured." >&2
            exit 1
        fi
        matches
        ;;
    delete)
        case "$lines" in
            *[!0-9,]*|"") echo "--delete needs comma-separated line numbers, e.g. 12,40" >&2; exit 1 ;;
        esac
        backup="$file.bak.$(date +%Y%m%d%H%M%S)"
        (umask 077 && cp "$file" "$backup")
        chmod 600 "$backup"
        tmp=$(mktemp "$file.XXXXXX")
        awk -v del="$lines" '
            BEGIN { n = split(del, d, ","); for (i = 1; i <= n; i++) drop[d[i]] = 1 }
            !(NR in drop)
        ' "$file" > "$tmp"
        chmod 600 "$tmp"
        mv "$tmp" "$file"
        removed=$(( $(wc -l < "$backup") - $(wc -l < "$file") ))
        echo "Removed $removed line(s) from $file."
        echo "Backup (still contains the secrets): $backup"
        echo "Check the result, then: trash '$backup'"
        echo
        echo "Open zsh sessions keep their own copy of history and may write the lines back."
        echo "Close other terminal tabs, and run 'exec zsh' in this one."
        echo "Rotate any real secret you removed; deleting it here does not undo the exposure."
        ;;
esac
