#!/usr/bin/env bash
set -euo pipefail

GREEN=$(tput setaf 2)
RESET=$(tput sgr0)
INSTALL_DIR="$HOME/.local/dotfiles"

main() {
  if [ -d "$INSTALL_DIR" ]; then
    echo "Removing existing dotfiles directory: $INSTALL_DIR"
    rm -rf "$INSTALL_DIR"
  fi

  echo "Creating installation directory: $INSTALL_DIR"
  mkdir -p "$INSTALL_DIR"

  echo "Cloning dotfiles repository..."
  git clone https://github.com/nabinno/dotfiles.git "$INSTALL_DIR"

  echo "Copying dotfiles to home directory..."
  rsync -av \
    --exclude='.git' \
    --exclude='.github' \
    --exclude='.config/herdr/' \
    --exclude='.config/litellm-minimax/' \
    --exclude='.config/litellm-together/' \
    --exclude='install.sh' \
    --exclude='README.md' \
    --exclude='LICENSE' \
    --exclude='dotfiles.jpg' \
    --exclude='go.mod' \
    --exclude='go.sum' \
    --exclude='Dockerfile' \
    "$INSTALL_DIR/" "$HOME/"

  # These tools keep runtime files (sockets, logs) next to the
  # tracked ones, so symlink only the tracked files instead of copying.
  for f in .config/herdr/config.toml .config/litellm-minimax/* .config/litellm-together/config.yaml; do
    mkdir -p "$HOME/$(dirname "$f")"
    ln -sfn "$INSTALL_DIR/$f" "$HOME/$f"
  done

  # WSL networking and the PowerShell profile live in the Windows user profile, not Linux $HOME.
  bash "$INSTALL_DIR/.win32/install-wsl.sh"
  bash "$INSTALL_DIR/.win32/install-pwsh.sh"

  cat <<EOF
${GREEN}
       __      __  _____ __
  ____/ /___  / /_/ __(_) /__  _____
 / __  / __ \/ __/ /_/ / / _ \/ ___/
/ /_/ / /_/ / /_/ __/ / / __ (__)
\__,_/\____/\__/_/ /_/_/\___/____/
                                     ...is now installed!
${RESET}
EOF
}

main
