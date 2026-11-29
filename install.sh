#!/usr/bin/env bash
set -euo pipefail

DOTFILES_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

link_file() {
    local src="$1"
    local dst="$2"

    if [[ "$src" == "$dst" ]]; then
        return 0
    fi

    mkdir -p "$(dirname "$dst")"

    if [[ -L "$dst" ]]; then
        local current_target
        current_target="$(readlink "$dst")"
        if [[ "$current_target" == "$src" ]]; then
            echo "[OK]      $dst -> $src"
            return 0
        fi
        rm "$dst"
    elif [[ -e "$dst" ]]; then
        local backup="${dst}.bak.$(date +%Y%m%d%H%M%S)"
        echo "[BACKUP]  $dst -> $backup"
        mv "$dst" "$backup"
    fi

    ln -s "$src" "$dst"
    echo "[LINKED]  $dst -> $src"
}

echo "=== Deploying dotfiles from ${DOTFILES_DIR} ==="

# Home directory dotfiles
HOME_FILES=(
    ".zshrc"
    ".zshenv"
    ".p10k.zsh"
    ".zfunc"
    ".tmux.conf"
    ".vimrc"
    ".emacs.d"
    ".aspell.conf"
    ".quiltrc-dpkg"
    ".alacritty.toml"
)

for item in "${HOME_FILES[@]}"; do
    if [[ -e "${DOTFILES_DIR}/${item}" ]]; then
        link_file "${DOTFILES_DIR}/${item}" "${HOME}/${item}"
    fi
done

# ~/.config subdirectories
CONFIG_ITEMS=(
    "herdr/config.toml"
    "zed/settings.json"
    "zed/keymap.json"
)

for item in "${CONFIG_ITEMS[@]}"; do
    if [[ -e "${DOTFILES_DIR}/.config/${item}" ]]; then
        link_file "${DOTFILES_DIR}/.config/${item}" "${HOME}/.config/${item}"
    fi
done

echo "=== Setup complete ==="
