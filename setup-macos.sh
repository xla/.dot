#!/bin/bash
# Run as your normal user. Compatible with macOS's system Bash 3.2.
set -euo pipefail
trap 'printf "\nSetup failed at line %s. Fix the error above and rerun.\n" "$LINENO" >&2' ERR

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
DRY_RUN=0
LINKS_ONLY=0
APPS=1
CHANGE_SHELL=1
BACKUP_ROOT="$HOME/.dotfiles-backups/$(date +%Y%m%d-%H%M%S)-$$"

usage() {
    printf '%s\n' \
        'Usage: ./setup-macos.sh [--dry-run] [--links-only] [--no-apps] [--no-shell]' \
        '' \
        '  --dry-run     Print actions without changing anything (works on any OS).' \
        '  --links-only  Only link configs; do not install tools or change the shell.' \
        '  --no-apps     Skip Ghostty, Dropbox, BetterDisplay, ChatGPT, Zen, Brave, Firefox, Alfred, Claude, Claude Code and Rectangle.' \
        '                To skip only some on this machine, list their casks in ~/.config/dotfiles/skip-apps.' \
        '  --no-shell    Do not register fish or change your login shell.' \
        '' \
        'Existing configs are backed up under ~/.dotfiles-backups before linking.'
}

for arg in "$@"; do
    case "$arg" in
        --dry-run) DRY_RUN=1 ;;
        --links-only) LINKS_ONLY=1 ;;
        --no-apps) APPS=0 ;;
        --no-shell) CHANGE_SHELL=0 ;;
        --help|-h) usage; exit 0 ;;
        *) usage >&2; exit 2 ;;
    esac
done

log() { printf '\n==> %s\n' "$*"; }
run() {
    printf '+'
    printf ' %q' "$@"
    printf '\n'
    if [ "$DRY_RUN" -eq 0 ]; then "$@"; fi
}

# Back up files, directories and broken symlinks without deleting their contents.
backup() {
    local target="$1" relative="${1#"$HOME"/}"
    if [ -e "$target" ] || [ -L "$target" ]; then
        run mkdir -p "$(dirname "$BACKUP_ROOT/$relative")"
        run mv "$target" "$BACKUP_ROOT/$relative"
    fi
}
link() {
    local source="$1" target="$2"
    if [ ! -e "$source" ]; then
        printf 'Missing source: %s\n' "$source" >&2
        exit 1
    fi
    # Also handles an existing ~/.config symlink into this repository.
    if [ "$source" -ef "$target" ]; then
        printf 'Already linked: %s\n' "$target"
        return
    fi
    # Moving an ancestor of the checkout would break the repository itself.
    if [ -d "$target" ] && [ ! -L "$target" ]; then
        case "$ROOT/" in
            "$(cd "$target" && pwd -P)/"*)
                printf 'Refusing to replace directory containing the checkout: %s\n' "$target" >&2
                exit 1 ;;
        esac
    fi
    backup "$target"
    run mkdir -p "$(dirname "$target")"
    run ln -s "$source" "$target"
}

if [ -z "${HOME:-}" ] || [ "$HOME" = / ]; then
    printf 'HOME must point to your home directory.\n' >&2
    exit 1
fi
if [ "$DRY_RUN" -eq 0 ]; then
    if [ "$(uname -s)" != Darwin ]; then
        printf 'This setup requires macOS. Use --dry-run to inspect it elsewhere.\n' >&2
        exit 1
    fi
    if [ "$(id -u)" -eq 0 ]; then
        printf 'Run as your normal user, not with sudo.\n' >&2
        exit 1
    fi
fi

# Deliberately use the standard paths that fish exports, not inherited XDG,
# GOBIN or NVIM_APPNAME overrides from the invoking shell.
export XDG_CONFIG_HOME="$HOME/.config"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_STATE_HOME="$HOME/.local/state"
export XDG_CACHE_HOME="$HOME/.cache"
export GOBIN="$HOME/.local/bin"
export GOPATH="$HOME/.local/share/go"
export CARGO_HOME="$HOME/.cargo"
export RUSTUP_HOME="$HOME/.rustup"
export npm_config_prefix="$HOME/.node_modules"
unset NVIM_APPNAME VIMINIT EXINIT

if [ "$LINKS_ONLY" -eq 0 ]; then
    log 'Xcode command-line tools'
    if [ "$DRY_RUN" -eq 1 ]; then
        printf 'Would request Xcode command-line tools if missing.\n'
    elif ! xcode-select -p >/dev/null 2>&1; then
        xcode-select --install
        printf 'Finish the command-line tools installer, then rerun this script.\n'
        exit 1
    fi

    log 'Homebrew'
    BREW="$(command -v brew || true)"
    if [ -z "$BREW" ]; then
        if [ "$(uname -m)" = arm64 ]; then BREW=/opt/homebrew/bin/brew; else BREW=/usr/local/bin/brew; fi
    fi
    if [ ! -x "$BREW" ]; then
        if [ "$DRY_RUN" -eq 1 ]; then
            printf 'Would download and run the official Homebrew installer.\n'
        else
            installer="$(mktemp)"
            curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh -o "$installer"
            /bin/bash "$installer"
            rm -f "$installer"
        fi
    fi
    if [ "$DRY_RUN" -eq 0 ]; then
        eval "$("$BREW" shellenv)"
        BREW_PREFIX="$("$BREW" --prefix)"
    else
        BREW_PREFIX="${BREW%/bin/brew}"
    fi
    export PATH="$BREW_PREFIX/opt/llvm/bin:$BREW_PREFIX/opt/less/bin:$BREW_PREFIX/bin:$BREW_PREFIX/sbin:$HOME/.local/bin:$HOME/.cargo/bin:$HOME/.node_modules/bin:$PATH"
    run "$BREW" bundle --file="$ROOT/Brewfile"
    if [ "$APPS" -eq 1 ]; then
        # Apps this machine opts out of: one cask per line in an untracked file,
        # e.g. "dropbox". brew bundle leaves those casks alone.
        APPS_SKIP_FILE="$XDG_CONFIG_HOME/dotfiles/skip-apps"
        skip_apps="${HOMEBREW_BUNDLE_CASK_SKIP:-}"
        if [ -f "$APPS_SKIP_FILE" ]; then
            skip_apps="$skip_apps $(sed -e 's/#.*//' "$APPS_SKIP_FILE" | tr -s ' \t\n' ' ')"
        fi
        skip_apps="$(printf '%s' "$skip_apps" | tr -s ' ' | sed -e 's/^ //' -e 's/ $//')"
        if [ -n "$skip_apps" ]; then printf 'Skipping apps on this machine: %s\n' "$skip_apps"; fi
        run env HOMEBREW_BUNDLE_CASK_SKIP="$skip_apps" "$BREW" bundle --file="$ROOT/Brewfile.apps"
    fi
    # Homebrew's unversioned Python commands live in the formula's libexec/bin,
    # not necessarily in the top-level bin (which may expose only python3.x).
    if [ "$DRY_RUN" -eq 0 ]; then
        PYTHON_BIN="$("$BREW" --prefix python)/libexec/bin"
    else
        PYTHON_BIN="$BREW_PREFIX/opt/python@3/libexec/bin"
    fi
    export PATH="$PYTHON_BIN:$PATH"
fi

log 'Linking macOS configs (leaving untracked files and Linux configs alone)'
for file in .bash_profile .gitconfig .dircolors .vimrc; do
    link "$ROOT/$file" "$HOME/$file"
done
link "$ROOT/.vim" "$HOME/.vim"
# The repository's .config/nvim -> ../.vim is NOT valid when linked directly.
link "$ROOT/.vim" "$HOME/.config/nvim"
for file in \
    git/ignore gh/config.yml \
    fish/config.fish fish/conf.d/rustup.fish \
    fish/functions/fish_prompt.fish fish/functions/fish_title.fish \
    kitty/kitty.conf ghostty/config.ghostty \
    ghostty/themes/exposed ghostty/themes/shady \
    herdr/config.toml \
    alacritty/alacritty.yml alacritty/alacritty.toml \
    htop/htoprc; do
    link "$ROOT/.config/$file" "$HOME/.config/$file"
done
for file in themes/exposed.json themes/shady.json; do
    link "$ROOT/.pi/agent/$file" "$HOME/.pi/agent/$file"
done
# Pi rewrites its settings.json (model, changelog version), so it is a local
# copy seeded with only the repo's base settings; other keys are preserved.
seed_settings() {
    local base="$1" target="$2"
    if [ ! -e "$base" ]; then
        printf 'Missing source: %s\n' "$base" >&2
        exit 1
    fi
    run mkdir -p "$(dirname "$target")"
    if [ -L "$target" ] && [ ! -e "$target" ]; then
        run rm "$target"
    elif [ -L "$target" ]; then
        # Replace a legacy symlink with a regular copy of its current contents.
        run cp "$target" "$target.tmp"
        run mv -f "$target.tmp" "$target"
    fi
    run python3 - "$base" "$target" <<'PY'
import json, os, sys
base, target = sys.argv[1:]
settings = {}
if os.path.exists(target):
    with open(target) as f:
        settings = json.load(f)
settings.update(json.load(open(base)))
with open(target, "w") as f:
    json.dump(settings, f, indent=2)
    f.write("\n")
PY
}
seed_settings "$ROOT/.pi/agent/settings.base.json" "$HOME/.pi/agent/settings.json"
# Claude Code's settings.json is linked: Claude writes through the link, so
# changes it saves (model, plugins, permissions) show up in this repository.
# It holds no credential: api-key.sh (apiKeyHelper) reads the OpenRouter key
# from the Keychain. Move a token out of a local settings.json first, since
# linking replaces that file (the file itself is kept in the backups).
SECURITY="${DOTFILES_SECURITY:-/usr/bin/security}"
CLAUDE_KEYCHAIN_SERVICE=claude-code-openrouter
migrate_claude_token() {
    local settings="$HOME/.claude/settings.json"
    if [ ! -f "$settings" ] || [ -L "$settings" ]; then return; fi
    if [ "$DRY_RUN" -eq 1 ]; then
        printf 'Would move ANTHROPIC_AUTH_TOKEN from %s into the Keychain, if set.\n' "$settings"
        return
    fi
    # The token goes to security on stdin, never on a command line.
    python3 - "$settings" "$SECURITY" "$CLAUDE_KEYCHAIN_SERVICE" <<'PY'
import getpass, json, subprocess, sys
settings, security, service = sys.argv[1:]
try:
    token = (json.load(open(settings)).get("env") or {}).get("ANTHROPIC_AUTH_TOKEN")
except (OSError, ValueError):
    token = None
if not token:
    sys.exit(0)
if any(c in token for c in '"\\\n'):
    sys.exit("ANTHROPIC_AUTH_TOKEN has unexpected characters; add it to the Keychain by hand.")
command = ('add-generic-password -U -a "%s" -s %s -l "Claude Code OpenRouter key" '
           '-T /usr/bin/security -w "%s"\n' % (getpass.getuser(), service, token))
subprocess.run([security, "-i"], input=command, text=True, check=True, capture_output=True)
print("Moved ANTHROPIC_AUTH_TOKEN from %s into the Keychain (%s)." % (settings, service))
PY
}
migrate_claude_token
link "$ROOT/.claude/statusline.sh" "$HOME/.claude/statusline.sh"
link "$ROOT/.claude/api-key.sh" "$HOME/.claude/api-key.sh"
link "$ROOT/.claude/settings.json" "$HOME/.claude/settings.json"
if [ "$DRY_RUN" -eq 0 ] && ! "$SECURITY" find-generic-password -s "$CLAUDE_KEYCHAIN_SERVICE" >/dev/null 2>&1; then
    printf 'Claude Code has no OpenRouter key yet. Add it (prompts for the value):\n'
    printf '  security add-generic-password -U -a "$USER" -s %s -w\n' "$CLAUDE_KEYCHAIN_SERVICE"
fi
# Link each skill individually so locally installed skills (e.g. rex) survive.
for skill in conventional-commit unslop; do
    link "$ROOT/.agents/skills/$skill" "$HOME/.agents/skills/$skill"
done
link "$ROOT/.cargo/config.toml" "$HOME/.cargo/config.toml"
# VS Code uses Application Support rather than ~/.config/Code on macOS.
link "$ROOT/.config/Code/User/settings.json" "$HOME/Library/Application Support/Code/User/settings.json"

if [ "$LINKS_ONLY" -eq 1 ]; then
    log "Configs linked. Backups (if needed): $BACKUP_ROOT"
    exit 0
fi

log 'Herdr configuration and official Pi state integration'
run "$BREW_PREFIX/bin/herdr" config check
run env PI_CODING_AGENT_DIR="$HOME/.pi/agent" "$BREW_PREFIX/bin/herdr" integration install pi

log 'Neovim Python provider'
run mkdir -p "$HOME/.local/bin" "$HOME/.vim/tmp/swap" "$HOME/.vim/tmp/undo"
run "$PYTHON_BIN/python" -m venv "$HOME/.venvs/neovim"
run "$HOME/.venvs/neovim/bin/python" -m pip install --upgrade pip pynvim

log 'Neovim Ruby, Perl and Node.js providers'
# Paths must match g:ruby_host_prog / $PERL5LIB / g:node_host_prog in .vim/init.vim.
run mkdir -p "$HOME/.local/share/gem/ruby" "$HOME/perl5"
run env GEM_HOME="$HOME/.local/share/gem/ruby" "$BREW_PREFIX/opt/ruby/bin/gem" install --no-document neovim
run env PERL_MM_OPT="INSTALL_BASE=$HOME/perl5" PERL_MB_OPT="--install_base $HOME/perl5" \
    "$BREW_PREFIX/bin/cpanm" --notest --local-lib "$HOME/perl5" Neovim::Ext
# npm_config_prefix (exported above) puts it in ~/.node_modules.
run "$BREW_PREFIX/bin/npm" install --global --no-fund --no-audit neovim

log 'Rust stable toolchain'
if [ ! -x "$HOME/.cargo/bin/rustup" ]; then
    # This also handles a stale Homebrew rustup-init symlink from older setups.
    backup "$HOME/.cargo/bin/rustup"
    if [ "$DRY_RUN" -eq 1 ]; then
        printf 'Would run https://sh.rustup.rs with -y --no-modify-path --default-toolchain stable.\n'
    else
        installer="$(mktemp)"
        curl --proto '=https' --tlsv1.2 -fsSL https://sh.rustup.rs -o "$installer"
        RUSTUP_INIT_SKIP_PATH_CHECK=yes /bin/sh "$installer" -y --no-modify-path --default-toolchain stable
        rm -f "$installer"
    fi
fi
run "$HOME/.cargo/bin/rustup" toolchain install stable
run "$HOME/.cargo/bin/rustup" default stable
run "$HOME/.cargo/bin/rustup" component add rust-src rustfmt clippy rust-analyzer

log 'Go development tools'
for tool in \
    golang.org/x/tools/gopls \
    golang.org/x/tools/cmd/goimports \
    mvdan.cc/gofumpt \
    honnef.co/go/tools/cmd/staticcheck \
    golang.org/x/vuln/cmd/govulncheck \
    github.com/go-delve/delve/cmd/dlv \
    github.com/cweill/gotests/gotests \
    github.com/fatih/gomodifytags \
    github.com/josharian/impl \
    gotest.tools/gotestsum; do
    run "$BREW_PREFIX/bin/go" install "$tool@latest"
done

log 'Rust development tools (initial compilation can take a while)'
for tool in cargo-nextest cargo-watch cargo-expand cargo-edit cargo-audit cargo-deny cargo-outdated bacon taplo-cli; do
    run "$HOME/.cargo/bin/cargo" install "$tool" --locked
done

log 'Neovim plugins, CoC extensions and Tree-sitter parsers'
MINPAC="$HOME/.vim/pack/minpac/opt/minpac"
if [ ! -f "$MINPAC/autoload/minpac.vim" ]; then
    if [ -e "$MINPAC" ] || [ -L "$MINPAC" ]; then
        printf 'Incomplete minpac checkout at %s; move it aside and rerun.\n' "$MINPAC" >&2
        exit 1
    fi
    run git clone --depth 1 https://github.com/k-takata/minpac.git "$MINPAC"
fi
export DOTFILES_ROOT="$ROOT"
# Separate processes: newly installed plugins only load on the second startup.
for stage in plugins editor; do
    run env DOTFILES_NVIM_STAGE="$stage" "$BREW_PREFIX/bin/nvim" --headless \
        --cmd 'let g:dotfiles_bootstrap = 1 | let g:coc_start_at_startup = 0' \
        -c 'lua dofile(vim.env.DOTFILES_ROOT .. "/scripts/bootstrap-nvim.lua")'
done

log 'Checking fish and toolchain startup'
run "$BREW_PREFIX/bin/fish" --no-execute "$ROOT/.config/fish/config.fish"
run "$BREW_PREFIX/bin/fish" -c 'for tool in pi herdr gh nvim node npm python3 rg fzy fzf tree-sitter terraform-ls lua-language-server gopls goimports gofumpt staticcheck govulncheck dlv gotests gomodifytags impl gotestsum golangci-lint cargo rustc rust-analyzer rustfmt bacon taplo; command -q $tool; or exit 1; end'
run "$HOME/.venvs/neovim/bin/python" -c 'import pynvim'
run env GEM_HOME="$HOME/.local/share/gem/ruby" "$HOME/.local/share/gem/ruby/bin/neovim-ruby-host" --version
run env PERL5LIB="$HOME/perl5/lib/perl5" "$BREW_PREFIX/opt/perl/bin/perl" -MNeovim::Ext -e 1
# Start the Node.js host the way Neovim does (node <g:node_host_prog>), from a
# minimal environment without fish's npm_config_prefix.
run env -i HOME="$HOME" TERM=dumb PATH="$BREW_PREFIX/bin:/usr/bin:/bin" "$BREW_PREFIX/bin/nvim" --headless \
    --cmd 'let g:coc_start_at_startup = 0' \
    -c 'lua local ok, err = pcall(function() local p, e = unpack(vim.fn["provider#node#Detect"]()); assert(e == "" and vim.fn.executable(p) == 1, "Node.js host: " .. (e ~= "" and e or p)); assert(vim.fn["provider#node#Require"]({ name = "node", orig_name = "node" }) > 0, "Node.js host did not start") end); if not ok then io.stderr:write(tostring(err) .. "\n"); vim.cmd("cquit 1") end' \
    -c 'qall!'
run "$HOME/.cargo/bin/rust-analyzer" --version
run "$HOME/.local/bin/gopls" version
run "$BREW_PREFIX/bin/pi" --version
run "$BREW_PREFIX/bin/herdr" --version
run "$BREW_PREFIX/bin/gh" --version

if [ "$CHANGE_SHELL" -eq 1 ]; then
    log 'Registering fish as the login shell (may ask for your password)'
    FISH="$BREW_PREFIX/bin/fish"
    if ! grep -Fxq "$FISH" /etc/shells; then
        if [ "$DRY_RUN" -eq 1 ]; then
            printf 'Would append %s to /etc/shells using sudo.\n' "$FISH"
        else
            printf '%s\n' "$FISH" | sudo tee -a /etc/shells >/dev/null
        fi
    fi
    if [ "$DRY_RUN" -eq 1 ]; then
        run chsh -s "$FISH"
    else
        current_shell="$(dscl . -read "/Users/$(id -un)" UserShell | awk '{print $2}')"
        if [ "$current_shell" != "$FISH" ]; then run chsh -s "$FISH"; fi
    fi
fi

if [ "$LINKS_ONLY" -eq 0 ]; then
    log 'Configuring fast keyboard repeat (re-login required to take full effect)'
    run defaults write NSGlobalDomain ApplePressAndHoldEnabled -bool false
    run defaults write NSGlobalDomain KeyRepeat -int 1
    run defaults write NSGlobalDomain InitialKeyRepeat -int 10
fi

log 'Setup complete. Open a new terminal, then run nvim.'
printf 'Backups (if needed): %s\n' "$BACKUP_ROOT"
printf 'PragmataPro is a commercial font; install your licensed copy separately.\n'
printf 'System preferences in .macos were NOT applied.\n'
