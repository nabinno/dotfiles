#!/usr/bin/env bash
set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

wrapper="$repo/.local/bin/grok-profile"
home="$tmp/home"
mkdir -p "$home"

# Stub grok: report the xAI profile environment and the arguments it received.
stub="$tmp/grok-stub"
cat > "$stub" <<'EOF'
#!/usr/bin/env bash
echo "home=${GROK_HOME:-UNSET} profile=${GROK_PROFILE:-UNSET} xai=${XAI_API_KEY:-UNSET} args=$*"
EOF
chmod +x "$stub"

# Stub Cursor Agent: report its environment; `status` answers like a signed-out CLI.
cursor_stub="$tmp/agent-stub"
cat > "$cursor_stub" <<'EOF'
#!/usr/bin/env bash
if [[ ${1:-} == status ]]; then echo "Not logged in"; exit 0; fi
echo "cursor home=${GROK_HOME:-UNSET} key=${CURSOR_API_KEY:-UNSET} config=${CURSOR_CONFIG_DIR:-UNSET} data=${CURSOR_DATA_DIR:-UNSET} args=$*"
EOF
chmod +x "$cursor_stub"

# The caller's shell carries API keys and a GROK_HOME; the wrapper must drop the
# keys for the profile it runs and replace the home for xAI profiles.
gp() {
  env -i HOME="$home" PATH="/usr/bin:/bin" GROK_PROFILE_BIN="$stub" \
    GROK_PROFILE_CURSOR_BIN="$cursor_stub" \
    XAI_API_KEY=caller-key CURSOR_API_KEY=caller-cursor-key \
    CURSOR_CONFIG_DIR="$tmp/caller-cursor" CURSOR_DATA_DIR="$tmp/caller-cursor-data" \
    GROK_HOME="$tmp/caller-home" bash "$wrapper" "$@"
}

expect_out() {
  local label=$1 pattern=$2 out
  shift 2
  out=$(gp "$@" 2>&1) || { echo "FAIL ($label): exited non-zero: $out" >&2; exit 1; }
  grep -Fq -- "$pattern" <<<"$out" || {
    echo "FAIL ($label): expected '$pattern', got: $out" >&2
    exit 1
  }
}

expect_fail() {
  local label=$1 pattern=$2 out code=0
  shift 2
  out=$(gp "$@" 2>&1) || code=$?
  (( code == 2 )) || { echo "FAIL ($label): expected exit 2, got $code: $out" >&2; exit 1; }
  grep -Fq -- "$pattern" <<<"$out" || {
    echo "FAIL ($label): expected '$pattern', got: $out" >&2
    exit 1
  }
}

expect_out "help" "Usage:" -h
expect_fail "no arguments" "Usage:"
expect_fail "invalid name" "Invalid profile name: Bad" Bad
expect_fail "name with slash" "Invalid profile name: ../x" ../x
expect_out "list shows team through Cursor Agent status" $'team\tNot logged in' list
expect_out "list without xAI profiles" "No xAI profiles yet" list

expect_out "team runs Cursor Agent, Cursor key dropped, -- stripped, Cursor dirs in team home" \
  "cursor home=UNSET key=UNSET config=$home/.grok-team data=$home/.grok-team args=-p hello" team -- -p hello
expect_out "team login passes through to agent" \
  "cursor home=UNSET key=UNSET config=$home/.grok-team data=$home/.grok-team args=login" team login
[[ -d $home/.grok-team ]] || { echo "FAIL: team home not created" >&2; exit 1; }
[[ $(stat -c %a "$home/.grok-team") == 700 ]] || {
  echo "FAIL: team home is not private (expected mode 700)" >&2
  exit 1
}
[[ ! -e $tmp/caller-cursor && ! -e $tmp/caller-cursor-data ]] || {
  echo "FAIL: caller CURSOR_CONFIG_DIR/CURSOR_DATA_DIR was used for team" >&2
  exit 1
}

expect_out "x runs grok with its own home, xAI key dropped" \
  "home=$home/.grok-x profile=x xai=UNSET args=-p hello" x -- -p hello
expect_out "subcommand passes through" \
  "home=$home/.grok-enterprise profile=enterprise xai=UNSET args=login --device-auth" enterprise login --device-auth
expect_out "no extra arguments" "profile=x xai=UNSET args=" x

[[ -d $home/.grok-x ]] || { echo "FAIL: profile dir not created" >&2; exit 1; }
[[ $(stat -c %a "$home/.grok-x") == 700 ]] || {
  echo "FAIL: profile dir is not private (expected mode 700)" >&2
  exit 1
}
[[ ! -e $tmp/caller-home ]] || { echo "FAIL: caller GROK_HOME was used for xAI" >&2; exit 1; }

echo '{"token":"test"}' > "$home/.grok-x/auth.json"
echo '{}' > "$home/.grok-enterprise/auth.json"
mkdir -p "$home/.grok-Bad" "$home/.grok-team"
expect_out "list shows xAI sign-in state" $'x\tcredentials saved' list
expect_out "list treats signed-out {} as not signed in" $'enterprise\tnot signed in' list
out=$(gp list)
if grep -Fq 'Bad' <<<"$out" || grep -Fq 'grok-team' <<<"$out" || [[ $(grep -c '^team' <<<"$out") != 1 ]]; then
  echo "FAIL: list showed an invalid name or a duplicate team entry: $out" >&2
  exit 1
fi

echo "OK: test_grok_profile.sh passed"
