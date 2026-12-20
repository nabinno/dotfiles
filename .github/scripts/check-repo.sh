#!/usr/bin/env bash
# Repo self-checks for nabinno/dotfiles. Run from anywhere inside the repo.
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
fail=0
note() { printf 'FAIL: %s\n' "$1" >&2; fail=1; }

# Every raw bootstrap URL must point to a file that exists in the repo. The
# install one-liner is copied into README.md, CLAUDE.md, Dockerfile and .zshrc;
# a drifted path (install vs install.sh) 404s silently.
while IFS= read -r hit; do
  [ -n "$hit" ] || continue
  loc=${hit%%:*}:$(printf '%s' "$hit" | cut -d: -f2)
  path=${hit##*/master/}
  [ -e "$path" ] || note "$loc: bootstrap URL .../master/$path has no matching file"
done < <(git grep -I -n -o -E 'raw\.github(usercontent)?\.com/nabinno/dotfiles/master/[A-Za-z0-9._/-]+' 2>/dev/null || true)

# Every bash script enables pipefail and nounset, so a failing command in a
# pipe (e.g. powershell | tr) cannot be masked. zsh rc files are sourced into
# interactive shells and are skipped by the bash-shebang filter.
while IFS= read -r f; do
  head -1 "$f" | grep -q bash || continue
  grep -Eq '^[[:space:]]*set[[:space:]]+-[a-zA-Z]*u' "$f" && grep -q pipefail "$f" \
    || note "$f: needs a 'set' line with -u and pipefail"
done < <(git ls-files '*.sh' '.local/bin/*')

# The grok-profile stub tests run without any sign-in or network access.
.github/scripts/test-grok-profile.sh || note '.github/scripts/test-grok-profile.sh failed'

[ "$fail" -eq 0 ] && echo 'repo checks passed'
exit "$fail"
