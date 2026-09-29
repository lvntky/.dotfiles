#!/usr/bin/env bash
set -euo pipefail

DOTFILES="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
MARTIAN_VER=1.1.0
NERD_VER=3.4.0

[[ $EUID -ne 0 ]] || { echo "root olarak çalıştırma" >&2; exit 1; }

PKGS=(
  stow git curl unzip xz fontconfig ncurses-term
  zsh tmux alacritty emacs xclip direnv ccache
  i3 i3status i3lock xss-lock dex-autostart network-manager-applet
  picom rofi rofi-themes feh brightnessctl pamixer libnotify dunst xrdb redshift
  rclone NetworkManager
  gcc gcc-c++ make cmake gdb valgrind clang-tools-extra ripgrep poppler-utils
  pandoc typst
  papirus-icon-theme materia-gtk-theme rsms-inter-fonts xdg-desktop-portal-gtk
)
sudo dnf install -y --skip-unavailable "${PKGS[@]}"

cd "$DOTFILES"
if ! git diff --quiet || ! git diff --cached --quiet; then
  echo "repo'da commit edilmemiş değişiklik var; önce commit/stash et" >&2
  exit 1
fi
stow --no-folding --target="$HOME" --adopt .
if [[ -n "$(git status --porcelain --untracked-files=no)" ]]; then
  echo "stow --adopt şu dosyaları devraldı, repo sürümüne dönülüyor:"
  git status --short --untracked-files=no
  git checkout -- .
fi

set +u
. "$HOME/.config/zsh/.zshenv"
set -u

ZSH_DIR="$XDG_DATA_HOME/oh-my-zsh"
clone() { [[ -e "$2" ]] || git clone --depth=1 "$1" "$2"; }
clone https://github.com/ohmyzsh/ohmyzsh.git "$ZSH_DIR"
clone https://github.com/romkatv/powerlevel10k.git "$ZSH_DIR/custom/themes/powerlevel10k"
clone https://github.com/zsh-users/zsh-autosuggestions.git "$ZSH_DIR/custom/plugins/zsh-autosuggestions"
clone https://github.com/zsh-users/zsh-syntax-highlighting.git "$ZSH_DIR/custom/plugins/zsh-syntax-highlighting"

FONT_DIR="$XDG_DATA_HOME/fonts"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
if [[ ! -d "$FONT_DIR/MartianMono" ]]; then
  curl -fsSL -o "$tmp/martian.zip" "https://github.com/evilmartians/mono/releases/download/v$MARTIAN_VER/martian-mono-$MARTIAN_VER-ttf.zip"
  mkdir -p "$FONT_DIR/MartianMono"
  unzip -qoj "$tmp/martian.zip" '*.ttf' -x '__MACOSX/*' -d "$FONT_DIR/MartianMono"
fi
if [[ ! -d "$FONT_DIR/NerdFontsSymbolsOnly" ]]; then
  curl -fsSL -o "$tmp/nerd.tar.xz" "https://github.com/ryanoasis/nerd-fonts/releases/download/v$NERD_VER/NerdFontsSymbolsOnly.tar.xz"
  mkdir -p "$FONT_DIR/NerdFontsSymbolsOnly"
  tar -xJf "$tmp/nerd.tar.xz" -C "$FONT_DIR/NerdFontsSymbolsOnly"
fi
fc-cache -f "$FONT_DIR"

mkdir -p "$HOME/Documents/Master" "$HOME/Dev"

zsh_path="$(command -v zsh)"
if [[ "$(getent passwd "$USER" | cut -d: -f7)" != "$zsh_path" ]]; then
  sudo usermod -s "$zsh_path" "$USER"
fi

if command -v gsettings >/dev/null; then
  gsettings set org.gnome.desktop.interface color-scheme prefer-dark || true
  gsettings set org.gnome.desktop.interface gtk-theme Adwaita || true
  gsettings set org.gnome.desktop.interface icon-theme Papirus-Dark || true
  gsettings set org.gnome.desktop.interface font-name 'Inter 12' || true
fi

systemctl --user daemon-reload || true

emacs --batch -l "$HOME/.emacs.d/init.el" -f lk/treesit-install-grammars \
  || echo "emacs paket/grammar kurulumu hata verdi; Emacs'i aç, M-x lk/treesit-install-grammars" >&2

cat <<'MSG'

Kalan manuel adımlar:
  1. Çıkış yapıp tekrar gir (zsh login shell, ~/.xprofile).
  2. rclone config                       (remote adı: gdrive)
  3. rclone bisync gdrive:Master ~/Documents/Master --filters-file ~/.config/rclone/master-bisync.filter --create-empty-src-dirs --resync
  4. systemctl --user enable --now drive-sync.timer
  5. Rust: curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path
  6. SSH anahtarı ekle: git -C ~/.dotfiles remote set-url origin git@github.com:lvntky/.dotfiles.git
  7. x86-lookup için Intel SDM: ~/doc/intel-sdm.pdf
MSG
