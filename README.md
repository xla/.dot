# Dotfiles

## Set up a Mac

Keep the checkout in place. Setup symlinks files in your home directory to it.
Check the name and email in [.gitconfig](.gitconfig) before installing.

```sh
git clone https://github.com/xla/.dot.git ~/.dot
cd ~/.dot
./setup-macos.sh --dry-run
./setup-macos.sh
```

Run as your normal user, not with `sudo`. If macOS prompts you to install the
Xcode command line tools, finish the installation and rerun setup.

The full install makes fish your login shell, speeds up key repeat and disables
press-and-hold for accents. Log out and back in for the keyboard changes to
take effect. `--no-shell` keeps your login shell but still changes key repeat.

Use `--no-apps` to skip [app installation](Brewfile.apps). Setup still links
app configs. To skip specific apps on one Mac, put one cask name per line in
`~/.config/dotfiles/skip-apps` before running setup.

Ghostty expects PragmataPro Mono Liga. Install your licensed copy separately
or change `font-family` in [the Ghostty config](.config/ghostty/config.ghostty).

## Update or undo links

Edits to linked files change the checkout. After pulling new configs or skills,
run `./setup-macos.sh --links-only` to refresh links and merge agent settings.
This requires `python3` but skips installs, shell changes and keyboard settings.

If a link would replace a file or directory, setup moves the original to
`~/.dotfiles-backups/<timestamp>-<pid>/` and preserves its relative path.
To undo a link, remove the symlink and move the backup back into place.

Setup backs up `~/.vim` and `~/.config/nvim` as whole directories. Both then
point to the checkout's `.vim` directory, so Vim and Neovim share plugins.

## Agent settings and skills

`~/.claude/settings.json` and `~/.pi/agent/settings.json` are private files,
not symlinks. On each run, values in the [Claude](.claude/settings.base.json)
and [Pi](.pi/agent/settings.base.json) defaults override matching local keys.
Other keys stay local. Keep provider and work settings out of the defaults.

Setup links `~/.claude/skills` to `~/.agents/skills`. Put local skills there.
If you had Claude-only skills, copy only the ones you want to share from the
backup. To share a skill through Git, add `.agents/skills/<name>/SKILL.md`
and rerun `./setup-macos.sh --links-only`.

## Terminal themes

Ghostty follows macOS appearance. Neovim and Pi switch between
[Exposed](.config/exposed/README.md) and [Shady](.pi/README.md) when the
terminal forwards appearance changes. Run `/reload` in open Pi sessions.

In Rex, open Themes in Settings, import [Shady](.config/ghostty/themes/shady)
and select it for dark mode. Rex stores a copy, so reimport it after palette
changes. If selection colors are missing, open Terminal settings and set the
selection background to `#fffacd` and foreground to `#000000`.

## Troubleshooting

Neovim uses CoC for language servers. Run `:CocInfo` and `:CocList services`
inside a project to check which servers started. Prettier skips projects
without a Prettier config.

Run the setup tests from the checkout. They use temporary home directories.

```sh
python3 -m unittest discover -s tests
```
