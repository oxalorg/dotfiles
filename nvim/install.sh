#!/bin/sh
# Install neovim + this config into $HOME, no sudo needed. Safe to re-run.
#
#   curl -fsSL https://raw.githubusercontent.com/oxalorg/dotfiles/master/nvim/install.sh | sh
#   curl -fsSL https://raw.githubusercontent.com/oxalorg/dotfiles/master/nvim/install.sh | sh -s -- --lsp
#
# --lsp also installs language servers and formatters with whichever of npm, uv/pipx and go exist.
set -eu

NVIM_VERSION=v0.12.7
FZF_VERSION=0.75.0
RG_VERSION=16.0.0
DOTFILES_RAW=${DOTFILES_RAW:-https://raw.githubusercontent.com/oxalorg/dotfiles/master/nvim}

BIN=$HOME/.local/bin
OPT=$HOME/.local/opt
CONFIG=${XDG_CONFIG_HOME:-$HOME/.config}/nvim

with_lsp=0
for arg in "$@"; do
  case $arg in
    --lsp) with_lsp=1 ;;
    *) echo "unknown argument: $arg" >&2; exit 1 ;;
  esac
done

say() { printf '==> %s\n' "$*"; }
have() { command -v "$1" >/dev/null 2>&1; }

for cmd in curl tar git; do
  have "$cmd" || { echo "missing required command: $cmd" >&2; exit 1; }
done

case $(uname -s) in
  Linux) os=linux ;;
  Darwin) os=macos ;;
  *) echo "unsupported OS: $(uname -s)" >&2; exit 1 ;;
esac
case $(uname -m) in
  x86_64 | amd64) arch=x86_64 ;;
  arm64 | aarch64) arch=arm64 ;;
  *) echo "unsupported architecture: $(uname -m)" >&2; exit 1 ;;
esac

mkdir -p "$BIN" "$OPT"
original_path=$PATH
export PATH="$BIN:$PATH"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# Downloads a .tar.gz and unpacks it into a fresh directory.
fetch() { # url dest
  rm -rf "$2" && mkdir -p "$2"
  curl -fsSL "$1" | tar -xz -C "$2"
}

nvim_is_recent() {
  have nvim || return 1
  nvim --version | head -n 1 | awk -F'[v.]' '{ exit !($2 > 0 || $3 >= 12) }'
}

if nvim_is_recent; then
  say "nvim: $(nvim --version | head -n 1) already installed"
else
  say "nvim: installing $NVIM_VERSION"
  fetch "https://github.com/neovim/neovim/releases/download/$NVIM_VERSION/nvim-$os-$arch.tar.gz" "$tmp/nvim"
  rm -rf "$OPT/nvim"
  mv "$tmp/nvim/nvim-$os-$arch" "$OPT/nvim"
  ln -sf "$OPT/nvim/bin/nvim" "$BIN/nvim"
fi

if have fzf; then
  say "fzf: already installed"
else
  say "fzf: installing $FZF_VERSION"
  fzf_os=$([ "$os" = macos ] && echo darwin || echo linux)
  fzf_arch=$([ "$arch" = x86_64 ] && echo amd64 || echo arm64)
  fetch "https://github.com/junegunn/fzf/releases/download/v$FZF_VERSION/fzf-$FZF_VERSION-${fzf_os}_$fzf_arch.tar.gz" "$tmp/fzf"
  mv "$tmp/fzf/fzf" "$BIN/fzf"
fi

if have rg; then
  say "ripgrep: already installed"
else
  say "ripgrep: installing $RG_VERSION"
  rg_arch=$([ "$arch" = x86_64 ] && echo x86_64 || echo aarch64)
  rg_target=$([ "$os" = macos ] && echo "$rg_arch-apple-darwin" || echo "$rg_arch-unknown-linux-musl")
  fetch "https://github.com/BurntSushi/ripgrep/releases/download/$RG_VERSION/ripgrep-$RG_VERSION-$rg_target.tar.gz" "$tmp/rg"
  mv "$tmp/rg/ripgrep-$RG_VERSION-$rg_target/rg" "$BIN/rg"
fi

if [ -L "$CONFIG" ]; then
  say "config: $CONFIG is a symlink, leaving it alone"
else
  say "config: downloading into $CONFIG"
  mkdir -p "$CONFIG"
  # nvim refuses to start with both init.vim and init.lua.
  [ -e "$CONFIG/init.vim" ] && mv "$CONFIG/init.vim" "$CONFIG/init.vim.bak"
  for file in init.lua nvim-pack-lock.json; do
    curl -fsSL "$DOTFILES_RAW/$file" -o "$tmp/$file"
    if [ -e "$CONFIG/$file" ] && ! cmp -s "$tmp/$file" "$CONFIG/$file"; then
      mv "$CONFIG/$file" "$CONFIG/$file.bak"
      say "config: backed up old $file to $file.bak"
    fi
    mv "$tmp/$file" "$CONFIG/$file"
  done
fi

say "plugins: installing"
nvim --headless +qa && echo

if [ "$with_lsp" = 1 ]; then
  if have npm; then
    say "lsp: npm packages"
    npm install -g pyright typescript vscode-langservers-extracted @tailwindcss/language-server prettier
  else
    say "lsp: npm not found, skipping pyright, tsc, eslint/html/css/json, tailwind, prettier"
  fi
  if have uv; then
    say "lsp: ruff"
    uv tool install ruff
  elif have pipx; then
    say "lsp: ruff"
    pipx install ruff
  else
    say "lsp: uv/pipx not found, skipping ruff"
  fi
  if have go; then
    say "lsp: go tools"
    go install golang.org/x/tools/gopls@latest
    go install golang.org/x/tools/cmd/goimports@latest
    go install github.com/nametake/golangci-lint-langserver@latest
    go install github.com/golangci/golangci-lint/v2/cmd/golangci-lint@latest
  else
    say "lsp: go not found, skipping gopls, goimports, golangci-lint"
  fi
fi

case ":$original_path:" in
  *":$BIN:"*) ;;
  *) say "add $BIN to your PATH, e.g. echo 'export PATH=\"\$HOME/.local/bin:\$PATH\"' >> ~/.bashrc" ;;
esac
say "done"
