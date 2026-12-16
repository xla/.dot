# Dotfiles

macOS shell, editor and terminal configuration. Neovim uses minpac, CoC (not
native LSP), and Tree-sitter. The setup supports Apple Silicon and Intel Macs.

## Pi theme

[Shady for Pi](.pi/README.md) ports the active Neovim Shady terminal palette and
highlighting rules. See that guide for installation, role mappings, limitations,
and validation commands.

[Shady for Herdr](.config/herdr/README.md) gives the session manager matching
chrome and readable agent-state colors, with a real Pi-in-Herdr session test.

[Exposed](.config/exposed/README.md) is the contrast-audited light counterpart
for Neovim, Ghostty, Pi, and Herdr. All four follow system-aware terminal
appearance, choosing Exposed in light mode and Shady in dark mode.

## Shady for Rex

Rex for macOS imports Ghostty themes directly. Use the existing
[Shady palette](.config/ghostty/themes/shady) so Rex and Ghostty share the same
terminal colors without maintaining two copies.

In Rex, open **Settings → Themes → Import Theme**, choose
`~/.dot/.config/ghostty/themes/shady` (adjust for your checkout location), then
select **shady** under **Dark Mode → Dark theme**. Leave the light theme as-is.
If Rex doesn't pick up Shady's selection colors, set the background to `#fffacd`
and the foreground to `#000000` under **Settings → Terminal → Selection**.

If Remote Control is already enabled, the CLI can import and select the theme
in one step (run from the checkout with one Rex app connected):

```sh
rex do client.theme.import path="$PWD/.config/ghostty/themes/shady"
```

Rex stores the imported palette in the app, not in `init.lua`. Re-import the
file after palette changes; `setup-macos.sh` does not change Rex's theme settings.

## Set up a Mac

Clone this repository somewhere permanent, then run as your normal user:

```sh
git clone https://github.com/xla/.dot.git ~/.dot # or use your existing checkout
cd ~/.dot
./setup-macos.sh --dry-run
./setup-macos.sh
```

The script uses its own location, so it works from any working directory and
does not require the name `~/.dot`.
Keep the checkout in place: your home configuration will be symlinked to it.

Options:

```sh
./setup-macos.sh --no-apps    # skip the GUI apps listed below
./setup-macos.sh --no-shell   # install everything, but don't change your login shell
./setup-macos.sh --links-only # link configs only; no downloads, installs or shell changes
```

`--dry-run` can be combined with any option and makes no changes. You can rerun
the setup after an interrupted installation or to update your tools and plugins.
An initial install needs internet access, disk space and time—especially for the
Rust cargo tools. Homebrew and `chsh` may request your password. **Do not run the
whole script with sudo.** If Xcode command-line tools are missing, the script
opens Apple's installer; finish it and rerun setup.

### What gets installed

- **Homebrew** if missing, plus everything in `Brewfile`: fish, Neovim, Git, GitHub CLI (`gh`),
  ripgrep, **fzy** (required by `neovim-fuzzy`), fzf, GNU less, htop, btop, fd, LLVM,
  Tree-sitter CLI, Node/npm, Python, Go, golangci-lint, Terraform LS and LuaLS.
- **Pi coding agent and Herdr** through Homebrew (`pi-coding-agent` and `herdr`),
  included in every installation, including `--no-apps`. Setup checks that both
  commands are available in fish and that their version commands succeed.
- **Neovim's providers**: Python (`pynvim` in `~/.venvs/neovim`; nothing is
  installed into the system Python), Ruby, Perl and Node.js (the `neovim` npm
  package in `~/.node_modules`, which `g:node_host_prog` points at, so it works
  outside fish too). Setup starts the Node.js host from a minimal environment to
  check it. Neovim >= 0.12 is required by the current Tree-sitter plugin.
- **Rust through rustup**: stable, rust-src, rustfmt, clippy and rust-analyzer.
  A broken legacy `~/.cargo/bin/rustup` symlink is backed up before reinstalling.
- **Go tools in `~/.local/bin`**: gopls, goimports, gofumpt, staticcheck,
  govulncheck, dlv, gotests, gomodifytags, impl and gotestsum.
- **Cargo tools**: cargo-nextest, cargo-watch, cargo-expand, cargo-edit,
  cargo-audit, cargo-deny, cargo-outdated, bacon and taplo-cli.
- **All minpac plugins from `.vimrc`**, followed by all ten CoC extensions in
  `g:coc_global_extensions`. The script waits for asynchronous plugin installs,
  propagates failures, and preserves additional CoC extensions you installed.
- **All 18 configured Tree-sitter parsers**, including Go, Rust, web languages,
  Lua, Vim, Markdown and TOML. Parsers are installed/updated synchronously and
  checked for loadable libraries and valid highlight queries.

CoC uses the `gopls` and `rust-analyzer` on your PATH, not machine-specific paths
or privately downloaded copies. LuaLS is installed by Homebrew and started via
CoC's `languageserver.lua` configuration; `coc-lua` is retained for its settings
schema, with its private downloader disabled. Project ESLint/Prettier configs
and dependencies still belong in each project's `package.json`. In particular,
Prettier only formats projects with a config (`prettier.requireConfig`).

`Brewfile.apps` is installed by default (skip with `--no-apps`) and contains only **Ghostty, Dropbox, BetterDisplay,
ChatGPT, Zen Browser, Brave Browser, Firefox, Alfred, Claude, Claude Code and Rectangle**. Existing app configurations
are still linked even with `--no-apps`; kitty, Alacritty and VS Code are not
installed by setup. To leave out only some apps on one machine, list their casks,
one per line, in `~/.config/dotfiles/skip-apps` (not tracked); setup passes them
to `brew bundle` as `HOMEBREW_BUNDLE_CASK_SKIP`, so reruns don't reinstall them:

```sh
mkdir -p ~/.config/dotfiles && echo dropbox >> ~/.config/dotfiles/skip-apps
```
The terminal configs use **PragmataPro**, a commercial font: install your licensed
copy separately, or change the configured font. It is not downloaded by setup.

### Links and backups

Setup links only the relevant, checked-in macOS configs:

- `~/.bash_profile`, `~/.gitconfig`, `~/.dircolors`, `~/.vimrc`, and `~/.vim`.
- `~/.config/nvim` directly to the checkout's `.vim` directory. The shared
  `init.vim` points to `.vimrc`; Vim and Neovim share settings and plugin files.
- `~/.config/git/ignore` (global ignore rules) and `~/.config/gh/config.yml`
  (GitHub CLI preferences, including `gh co` for `gh pr checkout`).
- The tracked fish config, prompt/title functions and rustup startup file.
- kitty, Ghostty (config and both Exposed/Shady themes), Alacritty (current TOML
  and legacy YAML) and htop.
- `~/.cargo/config.toml` (its Linux-only target section has no effect on macOS).
- VS Code settings in `~/Library/Application Support/Code/User/settings.json`.

The repository is authoritative for these managed configs, including both Pi
user themes and `~/.config/herdr/config.toml`.
Existing personal preferences in those files are backed up, not merged. Edit the
checkout to customize them; changing a linked file changes the repo.

Pi's `~/.pi/agent/settings.json` is the exception: Pi rewrites it (default
model, changelog version), so it is a local file. Setup only merges the keys from
`.pi/agent/settings.base.json` (the theme) into it and keeps everything else.

Claude Code's `~/.claude/settings.json` is linked to `.claude/settings.json`
(permissions, model, plugins, hooks, OpenRouter routing). Claude writes through
the link, so changes it saves, such as `/model` or a plugin install, show up in
`git status`; review them before committing. The file holds no credential:
`apiKeyHelper` runs `~/.claude/api-key.sh`, which reads the OpenRouter key from
the Keychain item `claude-code-openrouter`. Setup moves an
`ANTHROPIC_AUTH_TOKEN` from an existing local `settings.json` into that item
before linking, and otherwise prints how to add it:

```sh
security add-generic-password -U -a "$USER" -s claude-code-openrouter -w
```

Don't put credentials back into `env`: whatever Claude saves lands in this
repository. Setup also links `~/.claude/statusline.sh`, a one-line status line
showing model, folder, git branch, a context bar, session cost and duration.

Existing files, directories and broken symlinks at those destinations are moved
to `~/.dotfiles-backups/<timestamp>-<pid>/`, preserving their relative paths.
Correct links are left alone on subsequent runs. To undo a link, remove that
symlink and move the corresponding backup back to its original location.
Replacing an existing `~/.vim` or Neovim config directory backs up that entire
directory, including any local plugins/settings.

The script does **not** replace all of `~/.config` or `~/.cargo`: local state,
credentials, fish universal variables and untracked configs are left alone.
The shared `.vim/pack` plugin checkouts and `.vim/tmp` state live in this checkout
and are Git-ignored. `~/.gitconfig` contains this repository's Git identity;
review it if setting up a machine for someone else.

GitHub authentication is not configured by setup. Run `gh auth login` separately;
existing `~/.config/gh/hosts.yml` and keychain credentials are left untouched.

Fish gives Homebrew-managed commands precedence over older local installations,
with architecture-appropriate Homebrew paths, `~/.local/bin`,
`~/.cargo/bin`, and `~/.node_modules/bin`. `GOBIN` is `~/.local/bin`, and `GOPATH`
is `~/.local/share/go`. Startup preserves macOS's launchd SSH agent rather than
creating one or loading a machine-specific key. Add your own keys explicitly:

```sh
ssh-add --apple-use-keychain ~/.ssh/<your-key>
```

Unless `--no-shell` is used, setup registers Homebrew fish in `/etc/shells` and
sets it as your login shell. Open a new terminal after installation. The existing
`.macos` preferences script is **not executed** (it includes broad system and
security-related changes). Linux/X11/systemd/browser-profile files are not linked.

## Pi and Herdr

After setup, run `pi` in a project directory. Use `/login` inside Pi to connect
your model provider; setup does not configure credentials. Start Herdr with
`herdr`. Setup links the repository's Pi settings and themes and Herdr config,
selecting **Exposed in light mode and Shady in dark mode** by default. Full setup
also validates Herdr's config and runs `herdr integration install pi` for official
agent lifecycle reporting. `--links-only` applies the configs without installing
the integration.

Pi credentials, sessions, other extensions, and Herdr sockets/logs/session state
are left untouched: setup replaces only the named config/theme files, never the
whole agent or Herdr directory. Run `/reload` in existing Pi sessions after setup;
restart Herdr or run `herdr server reload-config` to apply settings to a running
server. See the [Pi theme guide](.pi/README.md#install-and-select) and
[Herdr guide](.config/herdr/README.md#install) for details.

Both tools are managed by Homebrew; rerunning setup updates them along with the
other Homebrew packages. To update only these tools, use:

```sh
brew upgrade pi-coding-agent herdr
```

## Verify and maintain Neovim

After setup, open Neovim and check:

```vim
:checkhealth coc nvim-treesitter vim.treesitter vim.provider
:CocInfo
:CocList extensions
:CocList services
```

Open a Go file in a Go module and a Rust file in a Cargo workspace to check that
`gopls` and `rust-analyzer` start. For Lua, check the `lua` language service.

For manual maintenance:

```vim
:PackUpdate
:PackStatus
:CocUpdate
:CocRestart
:TSUpdate
```

Install a missing parser with `:TSInstall <language>`, or rerun setup to install
all configured parsers/extensions. The single source of truth for both lists is
`.vimrc`, also used through `.vim/init.vim`.

Rust and Go tool updates can be performed by rerunning setup. `cargo expand`
can require a nightly toolchain for some projects; stable remains the default.
Optional nightly support can be added with `rustup toolchain install nightly`.

## Offline setup tests

Use Homebrew's Python (3.11 or newer for the theme validators). Fish includes
its unversioned commands on PATH; from another shell you can run
`"$(brew --prefix python)/libexec/bin/python3"` explicitly.

```sh
bash -n setup-macos.sh
fish --no-execute .config/fish/config.fish
python3 -m unittest discover -s tests -v
```

Tests use temporary home directories and check backups, idempotency, broken
symlinks, a pre-existing `~/.config` symlink, checkout paths containing spaces,
dry-run safety and refusal to move a directory containing the checkout. When
fish/Neovim are available, they also check clean-home shell startup and Neovim's
first-call minpac initialization. They do not download anything or install/change
tools in your actual home directory.
