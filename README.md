# nabinno's dotfiles

Personal dotfiles repository for Unix-like systems with modular configurations for Zsh and Emacs development environments.

<img src=dotfiles.jpg width=400 /> <sup id="a1">[[1]](#f1)</sup>

## Features

- **Modular Emacs Configuration**: 100+ feature-specific modules using modern `leaf` package manager
- **Intelligent Zsh Functions**: Autoloaded functions with Go utilities for complex shell operations
- **Cross-Platform Support**: OS detection and platform-specific initialization
- **Development Tools Integration**: LSP, Git workflows, language-specific configurations
- **Claude Code Integration**: AI-assisted development with Emacs integration

## Quick Start

### Prerequisites
1. Install Zsh
2. [Connect to GitHub with SSH](https://docs.github.com/authentication/connecting-to-github-with-ssh/generating-a-new-ssh-key-and-adding-it-to-the-ssh-agent?platform=linux)

### Installation
```sh
sh -c "$(curl -fsSL https://raw.github.com/nabinno/dotfiles/master/install.sh)"
```

### Setup
**Antigravity CLI (Linux / macOS):**

The Zsh `init-llm` module installs `agy` when it is missing, using the
[official installer](https://antigravity.google/cli/install.sh), and adds
`~/.local/bin` to `PATH`. The installer verifies the release checksum;
Antigravity CLI manages its own updates.

Run `agy` in your project directory and follow the first-run Google sign-in
instructions. Authentication state and session history stay local and are not
included in this repository.

This setup uses Antigravity CLI in place of Gemini CLI.

**Windows Claude Code (Pro / Enterprise / Bedrock):**

The Windows CMD launchers and their shared PowerShell script are stored under
`.win32/AppData/Roaming/`. Install them from the checkout in Windows PowerShell:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .win32\install-claude.ps1
```

Requires an existing `%USERPROFILE%\.local\bin\claude.exe` (native installer), Windows PowerShell,
and `%APPDATA%\npm` on `PATH`. Existing launcher files are backed up when changed.
In Windows CMD:

```bat
claude-pro
claude-enterprise
claude-bedrock -Profile your-aws-profile -Region ap-northeast-1
```

Pro, Enterprise, and Bedrock use separate configuration directories:
`%APPDATA%\claude-profiles\pro`, `%APPDATA%\claude-profiles\enterprise`, and
`%APPDATA%\claude-profiles\bedrock`, so the Pro and Enterprise claude.ai logins
stay apart. Sign in to Pro or Enterprise and configure AWS authentication locally as needed. The launcher
clears inherited Anthropic/provider overrides; Bedrock also clears direct AWS
credentials and selects the supplied AWS profile and region. Additional Claude
arguments are forwarded by `launch.ps1`. Credentials, profile settings, and
session history are not included in this repository.

**WSL Claude Code (Pro / Enterprise / Bedrock / Together):**

`.local/bin/claude-profile` is a standalone Bash launcher for use before wiring
up the aliases described below. Run it directly from the checkout:

```sh
./.local/bin/claude-profile pro
./.local/bin/claude-profile enterprise
./.local/bin/claude-profile bedrock --profile your-aws-profile --region ap-northeast-1
./.local/bin/claude-profile together
./.local/bin/claude-profile together --model MiniMaxAI/MiniMax-M3.1-Flash --base-url https://api.together.ai
./.local/bin/claude-profile pro -- --resume
```

It runs the WSL `claude` executable on `PATH`, forwarding arguments and its exit
status. `CLAUDE_PROFILE_BIN` can specify an explicit executable path. It clears
inherited Anthropic/provider overrides and uses `~/.claude-pro`,
`~/.claude-enterprise`, `~/.claude-bedrock`, or `~/.claude-together` as
`CLAUDE_CONFIG_DIR`. Pro and Enterprise each need their own login;
existing `~/.claude` settings and sessions are not copied. Bedrock requires an
explicit AWS profile and region, and clears direct AWS credentials in the child
process. Optional `CLAUDE_BEDROCK_MODEL` and `CLAUDE_BEDROCK_SMALL_FAST_MODEL`
set Bedrock model overrides after clearing inherited variables.

Together mode uses Together AI's Anthropic-compatible Messages API endpoint
(`https://api.together.ai` by default, or `https://us-api.together.ai` via
`--base-url` / `CLAUDE_TOGETHER_BASE_URL`) and defaults to
`MiniMaxAI/MiniMax-M3.1-Flash`. Provide an API key via `TOGETHER_API_KEY` or
store it locally in `~/.claude-together/api-key` (`chmod 600`, not tracked).
Optional `CLAUDE_TOGETHER_MODEL` and `CLAUDE_TOGETHER_SMALL_FAST_MODEL` override
the default model.

To pin Enterprise to one organization, put `forceLoginMethod: "claudeai"` and
`forceLoginOrgUUID` in that profile's `settings.json` (`~/.claude-enterprise` or
`%APPDATA%\claude-profiles\enterprise`). It stays local and is not tracked here.

To install just the launcher:

```sh
install -Dm755 .local/bin/claude-profile "$HOME/.local/bin/claude-profile"
```

The Claude launcher aliases (`claude`, `ccb`, `ccbm`, `ccmanager`, `ccpro`, `ccent`, `cce`, `ccp`) and the `grok-*` wrappers are defined in `.zsh.d/function/init-llm`. The AWS profile names are not stored in this repository, so set them in your private `~/.zsh.d/init.zsh`. Without `CLAUDE_BEDROCK_PROFILE`, the Bedrock launchers stop with `--profile requires a value`.

```zsh
export CLAUDE_BEDROCK_PROFILE=your-aws-profile              # claude, ccb, ccmanager
export CLAUDE_BEDROCK_MINIMAX_PROFILE=your-minimax-profile  # ccbm only
CLAUDE_BEDROCK_MINIMAX_MASTER_KEY=your-local-key            # ccbm only; plain variable, not exported
export CLAUDE_BEDROCK_REGION=ap-northeast-1                 # optional; this is the default
```

The local MiniMax gateway (`ccbm`) reads its config from `~/.config/litellm-minimax/`. The tracked gateway files live in `.config/litellm-minimax/`; link them once:

```zsh
mkdir -p ~/.config/litellm-minimax
for f in config.yaml minimax_japanese_guard.py; do
  ln -sfn "$DOTFILES_PATH/.config/litellm-minimax/$f" ~/.config/litellm-minimax/$f
done
```

`install.sh` skips that directory so the links survive. The master key is not in the repository: `ccbm` reads `CLAUDE_BEDROCK_MINIMAX_MASTER_KEY` from your private `init.zsh`.

The Together AI gateway (`cct`) uses `.config/litellm-together/config.yaml`.
`install.sh` links it automatically. For an existing installation, link it once
and keep the Together API key in `~/.claude-together/api-key` or
`TOGETHER_API_KEY`:

```zsh
mkdir -p ~/.config/litellm-together
ln -sfn "$DOTFILES_PATH/.config/litellm-together/config.yaml" ~/.config/litellm-together/config.yaml
```

LiteLLM uses a second MiniMax deployment as the auto mode classifier. Start
`cct --permission-mode auto`, run a tool call, then check that `/status` shows
`Auto mode server: Enabled`. The classifier receives conversation context and
adds one model call for each response containing tool calls.

Other modes can be wired the same way in `init.zsh`:

```zsh
alias cctog='$HOME/.local/bin/claude-profile together --'
```

The correct variable is `CLAUDE_CONFIG_DIR` (not `CLAUDE_CONFI_DIR`). The launcher
runs as a separate process and leaves the parent shell environment unchanged.

**WSL Antigravity CLI (one profile per Google Workspace):**

`.local/bin/agy-profile` runs the Antigravity CLI (`agy`) with its own login,
conversations, settings, and MCP config per profile, in the same style as
`claude-profile`:

```sh
./.local/bin/agy-profile work
./.local/bin/agy-profile work -- -c
```

agy keeps its state in `~/.gemini` and `~/.config/antigravity` and has no
`CLAUDE_CONFIG_DIR` equivalent, so the launcher bind-mounts `~/.gemini-NAME` and
`~/.config/antigravity-NAME` over them with `bwrap` (bubblewrap). `HOME` stays the
same, so git, ssh, and gh work as usual inside the session; `sudo` does not.
`AGENTS.md`, `GEMINI.md`, and `skills` under `~/.gemini/config` are shared with
the default profile; set `AGY_PROFILE_SHARE` to change the list (add
`hooks.json` to share hooks). It clears inherited Gemini/Google API key and
gateway overrides in the child process, sets `AGY_PROFILE=NAME`, and refuses to
start a different profile inside one. `AGY_PROFILE_BIN` can specify an explicit
executable path. Each profile needs its own sign-in on first launch; nothing
from `~/.gemini` is copied.

To install just the launcher:

```sh
install -Dm755 .local/bin/agy-profile "$HOME/.local/bin/agy-profile"
```

Example `init.zsh` alias wiring (profile names stay local, not tracked here):

```zsh
export AGY_PROFILE_SHARE="AGENTS.md GEMINI.md skills hooks.json"
alias agy-work='$HOME/.local/bin/agy-profile work --'
```

**WSL Grok CLI and Cursor Agent profiles:**

`.local/bin/grok-profile` has two kinds of profile. `team` starts Cursor Agent
(`agent`) with its own sign-in, and keeps its config and data in `~/.grok-team`.
Any other NAME (e.g. `x`) runs the Grok CLI (`grok`) with `~/.grok-NAME` as
`GROK_HOME`, so each profile has its own sign-in, sessions, and memory. The bare
`grok` keeps using `~/.grok`.

```sh
./.local/bin/grok-profile list
./.local/bin/grok-profile x -- -p hello
./.local/bin/grok-profile team status
```

Each profile needs its own sign-in (`grok-profile NAME login`, or
`grok-profile team login` for Cursor Agent). API keys and location overrides from
the caller's shell are cleared for the child process. `GROK_PROFILE_BIN` and
`GROK_PROFILE_CURSOR_BIN` can specify explicit executables.

To install just the launcher:

```sh
install -Dm755 .local/bin/grok-profile "$HOME/.local/bin/grok-profile"
```

**WSL Networking:**

On WSL, `install.sh` applies `.win32/.wslconfig` to the Windows user profile
(`%USERPROFILE%\.wslconfig`). It sets `[wsl2] networkingMode=mirrored`, preserving
other settings and backing up an existing file before changing it. This requires
Windows 11 22H2 or later with a supported WSL version and allows WSL to reach
Windows services, including Chrome CDP, through `127.0.0.1`.

To apply just this configuration from an existing checkout:

```sh
bash .win32/install-wsl.sh
```

Save your work, run `wsl --shutdown` in Windows PowerShell, and reopen WSL to
activate the change. The installer does not stop WSL automatically.

**Connect to your running Windows Chrome:**

Shared agent skills and the Chrome CDP helper live in the public
[nabinno/agent-skills](https://github.com/nabinno/agent-skills) repository
(MIT). This repository does not ship the helper. The file is
`skills/agent-browser/agent-browser-current-browser/scripts/cdp`.

```sh
ghq get nabinno/agent-skills
~/.ghq.d/src/github.com/nabinno/agent-skills/scripts/sync.sh
mkdir -p "$HOME/.local/bin"
ln -sfn ~/.ghq.d/src/github.com/nabinno/agent-skills/skills/agent-browser/agent-browser-current-browser/scripts/cdp "$HOME/.local/bin/cdp"
```

`sync.sh` links each skill into the Claude Code, Codex, Grok, Antigravity,
and `.agents` skill directories. Run it again after a new skill is added.

- [agent-browser-current-browser](https://github.com/nabinno/agent-skills/blob/main/skills/agent-browser/agent-browser-current-browser/README.md) — drive the Chrome or Edge window already open on Windows, from WSL2
- [herdr-reorder-tabs](https://github.com/nabinno/agent-skills/blob/main/skills/herdr/herdr-reorder-tabs/README.md) — reorder tabs in the current Herdr session
- [wsl-clipboard-bridge](https://github.com/nabinno/agent-skills/blob/main/skills/wsl-clipboard-bridge/README.md) — copy and paste between WSL2 and the Windows clipboard, including Japanese text

**Zsh Environment:**
```sh
exec zsh -l
```

**Emacs Environment:**
```sh
emacs --debug-init -nw
```

## Architecture

### Configuration Structure
- **Root Level**: Core dotfiles (`.zshrc`, `.gitconfig`, `.screenrc`, etc.)
- **`.emacs.d/`**: Modular Emacs configuration with init system
- **`.zsh.d/function/`**: Zsh autoload functions with Go-based utilities

### Key Components
- **Emacs**: Uses `leaf` package manager with 100+ feature modules
- **Zsh Functions**: Autoloaded via `FPATH` with platform detection
- **Go Utilities**: Complex shell operations in `.zsh.d/function/`
- **Installation**: Clones to `~/.local/dotfiles` and copies files to `$HOME`

### Environment Variables
- `DOTFILES_PATH`: Automatically set (via `ghq` or `~/.local/dotfiles`)
- `FPATH`: Extended for custom function autoloading

## Development

### Testing Configuration
```sh
# Test Emacs configuration
emacs --debug-init

# Test Zsh functions
exec zsh -l

# Test Go utilities
cd .zsh.d/function && go run .
```

### Zsh Startup Diagnostics

Startup messages and per-module timings are disabled by default. To show them
for one shell, run `ZSH_INIT_VERBOSE=1 zsh -i`. Timings use Zsh's
`zsh/datetime` module rather than spawning `date` and `bc` for each module.
The active settings in `$HOME/.zshrc` and `$HOME/.zprofile` are copied files;
keep them in sync with the corresponding repository settings when editing them.

Optional Docker Compose/Machine, OCaml, FastCGI, legacy PowerShell, dnsmasq
provisioning, and the Ruby provisioning helper no longer run installation
checks on every startup. Run the corresponding `get-*` functions explicitly;
`ZSH_AUTO_INSTALL=1 zsh -i` restores these legacy startup checks (and may install
packages or change system configuration). Installed tools, shell functions,
completion, and the Windows PowerShell profile setup still load normally.

### Adding New Configurations
1. **Emacs**: Add `init-feature.el` to `.emacs.d/lisp/`
2. **Zsh**: Add function to `.zsh.d/function/` and call via `require` in `.zshrc`
3. **Go**: Extend utilities in `.zsh.d/function/` directory

---

## License
MIT

## Epilogue
>     A whale!
>     Down it goes, and more, and more
>     Up goes its tail!
>
>     -Buson Yosa

---

<b id="f1">[1]</b> "A selection of mallets, bores and files" (1700-1799, Robert Benard after Jacques-Raymond Lucotte) credited in Wellcome Collection is licensed by [CC 4.0 BY](https://creativecommons.org/licenses/by/4.0/) [↩](#a1)
