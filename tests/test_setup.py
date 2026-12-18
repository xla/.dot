"""Offline safety checks. Run: python3 -m unittest discover -s tests -v"""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]


class SetupTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="dotfiles setup ")
        self.addCleanup(self.tmp.cleanup)
        self.base = Path(self.tmp.name).resolve()
        self.home = self.base / "home"
        self.home.mkdir()
        self.repo = self.base / "checkout with spaces"
        self.repo.mkdir()
        # Copy only versioned config sources, never local credentials/state or
        # ignored plugin checkouts. Include new setup files before they are staged.
        tracked = subprocess.check_output(
            ["git", "ls-files", "-z"], cwd=ROOT
        ).decode().split("\0")
        sources = set(tracked) | {
            "setup-macos.sh", "Brewfile", "Brewfile.apps",
            ".agents/skills/xla-rust-style/SKILL.md",
            "scripts/bootstrap-nvim.lua",
            ".config/git/ignore", ".config/gh/config.yml", ".pi/agent/settings.base.json",
            ".claude/settings.base.json", ".claude/statusline.sh",
        }
        # Never copy private settings, even with the old paths still in the index.
        sources.difference_update({".claude/settings.json", ".claude/settings.local.json"})
        for relative in filter(None, sources):
            source = ROOT / relative
            target = self.repo / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            if source.is_symlink():
                target.symlink_to(os.readlink(source))
            else:
                shutil.copy2(source, target)
        # Let link-only tests run on Linux and in root-owned CI containers too.
        self.bin = self.base / "bin"
        self.bin.mkdir()
        for name, body in {
            "uname": 'if [ "$1" = "-m" ]; then echo arm64; else echo Darwin; fi',
            "id": 'if [ "$1" = "-u" ]; then echo 501; else echo testuser; fi',
        }.items():
            path = self.bin / name
            path.write_text("#!/bin/sh\n" + body + "\n")
            path.chmod(0o755)
        self.env = dict(os.environ, HOME=str(self.home),
                        PATH=str(self.bin) + os.pathsep + os.environ["PATH"])

    def run_setup(self, *args, success=True):
        result = subprocess.run(
            ["/bin/bash", str(self.repo / "setup-macos.sh"), *args],
            cwd=self.base, env=self.env, capture_output=True, text=True,
        )
        if success:
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        else:
            self.assertNotEqual(result.returncode, 0)
        return result

    def test_links_backup_and_repeat_run(self):
        (self.home / ".vimrc").write_text("old editor settings")
        (self.home / ".vim").mkdir()
        (self.home / ".vim" / "local.vim").write_text("keep me")
        (self.home / ".config" / "fish").mkdir(parents=True)
        (self.home / ".config" / "fish" / "fish_variables").write_text("local state")
        (self.home / ".gitconfig").symlink_to(self.home / "missing")
        self.run_setup("--links-only")
        self.assertEqual((self.home / ".vimrc").resolve(), self.repo / ".vimrc")
        self.assertEqual((self.home / ".config" / "nvim").resolve(), self.repo / ".vim")
        self.assertTrue((self.home / ".config" / "nvim" / "init.vim").is_file())
        # Configs for apps or tools not used on macOS are not linked.
        for gone in (".dircolors", ".bash_profile", ".cargo/config.toml", ".config/kitty",
                     ".config/alacritty", "Library/Application Support/Code"):
            self.assertFalse((self.home / gone).exists(), gone)
        self.assertEqual((self.home / ".config/fish/fish_variables").read_text(), "local state")
        self.assertFalse((self.home / ".config/spectrwm").exists())
        backup = list((self.home / ".dotfiles-backups").iterdir())
        self.assertEqual(len(backup), 1)
        self.assertEqual((backup[0] / ".vimrc").read_text(), "old editor settings")
        self.assertEqual((backup[0] / ".vim/local.vim").read_text(), "keep me")
        self.assertTrue((backup[0] / ".gitconfig").is_symlink())
        self.run_setup("--links-only")
        self.assertEqual(list((self.home / ".dotfiles-backups").iterdir()), backup)

    def test_xla_rust_style_links_without_replacing_other_skills(self):
        skills = self.home / ".agents/skills"
        local = skills / "local/SKILL.md"
        local.parent.mkdir(parents=True)
        local.write_text("local skill")
        for _ in range(2):
            self.run_setup("--links-only")
            source = self.repo / ".agents/skills/xla-rust-style"
            self.assertEqual((skills / "xla-rust-style").resolve(), source)
            self.assertTrue((skills / "xla-rust-style/SKILL.md").is_file())
            self.assertEqual(local.read_text(), "local skill")

    def test_claude_shares_general_skills_and_backs_up_existing_directory(self):
        skills = self.home / ".agents/skills"
        claude = self.home / ".claude/skills"
        previous = claude / "private/SKILL.md"
        previous.parent.mkdir(parents=True)
        previous.write_text("Claude only")
        new = self.repo / ".agents/skills/new-skill/SKILL.md"
        new.parent.mkdir()
        new.write_text("shared")
        self.run_setup("--dry-run", "--links-only")
        self.assertFalse(skills.exists())
        self.assertEqual(previous.read_text(), "Claude only")
        for _ in range(2):
            self.run_setup("--links-only")
            self.assertTrue(claude.is_symlink())
            self.assertEqual(claude.resolve(), skills)
            self.assertFalse((self.repo / ".claude/skills").is_symlink())
            self.assertEqual((claude / "new-skill/SKILL.md").resolve(), new)
            self.assertFalse(previous.exists())
            saved = list((self.home / ".dotfiles-backups").glob("*/.claude/skills/private/SKILL.md"))
            self.assertEqual([p.read_text() for p in saved], ["Claude only"])
        local = skills / "local/SKILL.md"
        local.parent.mkdir()
        local.write_text("installed later")
        self.assertEqual((claude / "local/SKILL.md").read_text(), "installed later")
        self.assertFalse((self.repo / ".agents/skills/local").exists())

    def test_xla_rust_style_retires_only_the_old_setup_link(self):
        old = self.home / ".agents/skills/rust-style"
        old.parent.mkdir(parents=True)
        old.symlink_to(self.repo / ".agents/skills/rust-style")
        self.run_setup("--links-only")
        self.assertFalse(old.is_symlink())
        backups = list((self.home / ".dotfiles-backups").iterdir())
        self.assertEqual(len(backups), 1)
        saved = backups[0] / ".agents/skills/rust-style"
        self.assertEqual(os.readlink(saved), str(self.repo / ".agents/skills/rust-style"))

        local = self.home / "my-rust-skill"
        old.symlink_to(local)
        self.run_setup("--links-only")
        self.assertEqual(os.readlink(old), str(local))

    def test_git_and_gh_configs_preserve_auth_and_back_up_preferences(self):
        for relative in (".config/git/ignore", ".config/gh/config.yml"):
            target = self.home / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text("old preferences")
        hosts = self.home / ".config/gh/hosts.yml"
        hosts.write_text("local authentication state")
        self.run_setup("--links-only")
        backups = list((self.home / ".dotfiles-backups").iterdir())
        self.assertEqual(len(backups), 1)
        for relative in (".config/git/ignore", ".config/gh/config.yml"):
            self.assertEqual((self.home / relative).resolve(), self.repo / relative)
            self.assertEqual((backups[0] / relative).read_text(), "old preferences")
        self.assertEqual(hosts.read_text(), "local authentication state")
        self.assertFalse(hosts.is_symlink())
        self.assertFalse((self.repo / ".config/gh/hosts.yml").exists())
        self.run_setup("--links-only")
        self.assertEqual(list((self.home / ".dotfiles-backups").iterdir()), backups)
        self.assertEqual(hosts.read_text(), "local authentication state")

    def test_gh_is_in_default_installation(self):
        self.assertIn('brew "gh"', (self.repo / "Brewfile").read_text().splitlines())
        result = self.run_setup("--dry-run", "--no-shell")
        self.assertIn("/bin/gh --version", result.stdout)
        self.assertIn("for tool in pi gh", result.stdout.replace("\\ ", " "))
        self.assertNotIn("auth login", result.stdout)
        self.assertEqual(list(self.home.iterdir()), [])

    def test_existing_config_symlink_does_not_create_link_loops(self):
        (self.home / ".config").symlink_to(self.repo / ".config")
        self.run_setup("--links-only")
        self.assertEqual((self.home / ".config/nvim").resolve(), self.repo / ".vim")
        self.assertFalse((self.repo / ".config/ghostty/config").exists())
        self.run_setup("--links-only")

    def test_ghostty_theme_pair_is_linked_and_backed_up(self):
        themes = self.home / ".config/ghostty/themes"
        themes.mkdir(parents=True)
        (themes / "exposed").write_text("old light theme")
        (themes / "personal").write_text("keep my theme")
        self.run_setup("--links-only")
        for name in ("exposed", "shady"):
            self.assertEqual((themes / name).resolve(),
                             self.repo / ".config/ghostty/themes" / name)
        self.assertEqual((themes / "personal").read_text(), "keep my theme")
        backups = list((self.home / ".dotfiles-backups").iterdir())
        self.assertEqual(len(backups), 1)
        self.assertEqual((backups[0] / ".config/ghostty/themes/exposed").read_text(),
                         "old light theme")
        self.run_setup("--links-only")
        self.assertEqual(list((self.home / ".dotfiles-backups").iterdir()), backups)
        settings = self.home / ".pi/agent/settings.json"
        self.assertFalse(settings.is_symlink())
        self.assertEqual(json.loads(settings.read_text()), {"theme": "exposed/shady"})

    def test_pi_settings_are_local_and_keep_model_choices(self):
        settings = self.home / ".pi/agent/settings.json"
        settings.parent.mkdir(parents=True)
        settings.write_text(json.dumps({"theme": "old", "defaultModel": "mine"}))
        self.run_setup("--links-only")
        self.assertEqual(json.loads(settings.read_text()),
                         {"theme": "exposed/shady", "defaultModel": "mine"})
        self.assertFalse(settings.is_symlink())

    def test_legacy_pi_settings_symlink_becomes_local_copy(self):
        settings = self.home / ".pi/agent/settings.json"
        settings.parent.mkdir(parents=True)
        legacy = self.repo / "legacy.json"
        legacy.write_text(json.dumps({"defaultModel": "mine"}))
        settings.symlink_to(legacy)
        self.run_setup("--links-only")
        self.assertFalse(settings.is_symlink())
        self.assertEqual(json.loads(settings.read_text()),
                         {"theme": "exposed/shady", "defaultModel": "mine"})
        self.assertEqual(json.loads(legacy.read_text()), {"defaultModel": "mine"})

    def test_claude_fresh_install_only_manages_portable_preferences(self):
        base = json.loads((self.repo / ".claude/settings.base.json").read_text())
        self.assertEqual(set(base), {"attribution", "statusLine", "outputStyle", "theme", "editorMode"})
        self.assertEqual(base["attribution"], {"commit": "", "pr": ""})
        self.assertEqual(base["statusLine"]["command"], "~/.claude/statusline.sh")
        result = self.run_setup("--links-only")
        self.assertNotIn("openrouter", result.stdout.lower())
        settings = self.home / ".claude/settings.json"
        self.assertFalse(settings.is_symlink())
        self.assertEqual(settings.stat().st_mode & 0o777, 0o600)
        self.assertEqual(json.loads(settings.read_text()), base)
        self.assertEqual((settings.parent / "statusline.sh").resolve(),
                         self.repo / ".claude/statusline.sh")
        self.assertFalse((settings.parent / "api-key.sh").is_symlink())
        for name in ("settings.json", "settings.local.json"):
            subprocess.run(["git", "check-ignore", "--no-index", "-q", f".claude/{name}"],
                           cwd=ROOT, check=True)

    def test_claude_private_settings_survive_migration_and_reruns(self):
        settings = self.home / ".claude/settings.json"
        settings.parent.mkdir()
        base = self.repo / ".claude/settings.base.json"
        original = base.read_bytes()
        private = {
            "model": "mine", "modelSettings": {"mine": {"effortLevel": "high"}},
            "env": {"ANTHROPIC_AUTH_TOKEN": "private-value"}, "apiKeyHelper": "local",
            "autoMode": {"environment": ["private-value"], "soft_deny": ["local-rule"]},
            "permissions": {"allow": ["local-rule"]}, "hooks": {"SessionStart": []},
            "enabledPlugins": {"private-plugin": True}, "extraKnownMarketplaces": {},
        }
        legacy = self.repo / ".claude/settings.json"
        old = json.dumps(dict(private, theme="old", statusLine={"custom": True},
                              attribution={"pr": "Generated with Claude Code"}))
        legacy.write_text(old)
        settings.symlink_to(legacy)
        helper = settings.parent / "api-key.sh"
        helper.write_text("local helper")
        self.run_setup("--dry-run", "--links-only")
        self.assertTrue(settings.is_symlink())
        expected = dict(private, **json.loads(original))
        expected["statusLine"]["custom"] = True
        for run in range(3):
            if run == 1:
                expected["newLocalSetting"] = "added by Claude"
                settings.write_text(json.dumps(dict(expected, theme="old")))
            result = self.run_setup("--links-only")
            self.assertNotIn("private-value", result.stdout + result.stderr)
            self.assertFalse(settings.is_symlink())
            self.assertEqual(settings.stat().st_mode & 0o777, 0o600)
            self.assertEqual(json.loads(settings.read_text()), expected)
            self.assertEqual(helper.read_text(), "local helper")
            self.assertEqual(legacy.read_text(), old)
            self.assertEqual(base.read_bytes(), original)

    def test_claude_broken_link_and_invalid_json(self):
        settings = self.home / ".claude/settings.json"
        settings.parent.mkdir()
        legacy = self.repo / ".claude/settings.json"
        settings.symlink_to(legacy)
        self.run_setup("--links-only")
        self.assertFalse(settings.is_symlink())
        self.assertFalse(legacy.exists())
        self.assertEqual(json.loads(settings.read_text()),
                         json.loads((self.repo / ".claude/settings.base.json").read_text()))
        settings.write_text("invalid JSON")
        self.run_setup("--links-only", success=False)
        self.assertEqual(settings.read_text(), "invalid JSON")

    def test_claude_directory_link_cannot_put_private_settings_in_checkout(self):
        (self.home / ".claude").symlink_to(self.repo / ".claude")
        result = self.run_setup("--links-only", success=False)
        self.assertIn("Refusing to store private settings", result.stderr)
        self.assertFalse((self.repo / ".claude/settings.json").exists())

    @unittest.skipUnless(shutil.which("jq"), "jq not installed")
    def test_claude_statusline_renders_one_line(self):
        payload = json.dumps({
            "model": {"display_name": "Opus"}, "workspace": {"current_dir": "/x/my-app"},
            "context_window": {"used_percentage": 42.7},
            "cost": {"total_cost_usd": 0.0213, "total_duration_ms": 62400},
        })
        out = subprocess.run([str(ROOT / ".claude/statusline.sh")], input=payload,
                             capture_output=True, text=True, check=True).stdout
        plain = re.sub(r"\x1b\[[0-9;]*m", "", out)
        self.assertEqual(plain, "[Opus] my-app " + "█" * 10 + " 42% | $0.02 | 1m 2s")

    def test_repo_agent_configs_override_preferences_but_preserve_state(self):
        managed = (".pi/agent/themes/exposed.json",
                   ".pi/agent/themes/shady.json")
        state = (".pi/agent/auth.json", ".pi/agent/sessions/local.jsonl")
        for relative in managed + state:
            target = self.home / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text("old local contents")
        self.run_setup("--links-only")
        backups = list((self.home / ".dotfiles-backups").iterdir())
        self.assertEqual(len(backups), 1)
        for relative in managed:
            self.assertEqual((self.home / relative).resolve(), self.repo / relative)
            self.assertEqual((backups[0] / relative).read_text(), "old local contents")
        for relative in state:
            self.assertEqual((self.home / relative).read_text(), "old local contents")
            self.assertFalse((self.home / relative).is_symlink())
            self.assertFalse((self.repo / relative).exists())
        self.run_setup("--links-only")
        self.assertEqual(list((self.home / ".dotfiles-backups").iterdir()), backups)

    @unittest.skipUnless(shutil.which("fish"), "fish not installed")
    def test_homebrew_node_takes_precedence_over_local_node(self):
        prefix = next((Path(p) for p in ("/opt/homebrew", "/usr/local")
                       if (Path(p) / "bin/brew").is_file()), None)
        if prefix is None or not (prefix / "bin/node").is_file():
            self.skipTest("Homebrew Node not installed")
        self.run_setup("--links-only")
        local_bin = self.home / ".local/bin"
        local_bin.mkdir(parents=True)
        node = local_bin / "node"
        node.write_text("#!/bin/sh\nexit 99\n")
        node.chmod(0o755)
        env = dict(self.env, XDG_CONFIG_HOME=str(self.home / ".config"))
        result = subprocess.run([shutil.which("fish"), "-c", "command -s node"],
                                env=env, capture_output=True, text=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), str(prefix / "bin/node"))

    def test_homebrew_python_libexec_has_the_command_setup_runs(self):
        brew = shutil.which("brew")
        if brew is None:
            self.skipTest("Homebrew not installed")
        prefix = subprocess.run([brew, "--prefix", "python"], capture_output=True,
                                text=True, timeout=30).stdout.strip()
        if not prefix or not Path(prefix).is_dir():
            self.skipTest("Homebrew Python not installed")
        self.assertTrue(os.access(Path(prefix) / "libexec/bin/python", os.X_OK))

    def test_python_provider_uses_homebrew_unversioned_commands(self):
        result = self.run_setup("--dry-run", "--no-shell")
        # libexec/bin holds only the unversioned names (python, pip): no python3.
        self.assertIn("/opt/python@3/libexec/bin/python -m venv", result.stdout)
        self.assertNotIn("libexec/bin/python3 -m venv", result.stdout)
        self.assertNotIn("/homebrew/bin/python3 -m venv", result.stdout)
        self.assertIn("$brew_prefix/opt/python@3/libexec/bin",
                      (self.repo / ".config/fish/config.fish").read_text())
        self.assertEqual(list(self.home.iterdir()), [])

    def test_apps_manifest_contains_only_requested_apps(self):
        entries = [line.strip() for line in (self.repo / "Brewfile.apps").read_text().splitlines()
                   if line.strip() and not line.lstrip().startswith("#")]
        self.assertEqual(entries, [
            'cask "ghostty"', 'cask "dropbox"', 'cask "betterdisplay"',
            'cask "chatgpt"', 'cask "zen"', 'cask "brave-browser"', 'cask "firefox"',
            'cask "alfred"', 'cask "claude"', 'cask "claude-code"', 'cask "rectangle"',
            'cask "linearmouse"',
        ])

    def test_no_homebrew_llvm_toolchain(self):
        for name in ("Brewfile", "setup-macos.sh", ".config/fish/config.fish"):
            self.assertNotIn("llvm", (self.repo / name).read_text().lower(), name)

    def test_btop_and_fd_are_in_default_installation(self):
        entries = (self.repo / "Brewfile").read_text().splitlines()
        self.assertIn('brew "btop"', entries)
        self.assertIn('brew "fd"', entries)

    def test_karabiner_is_no_longer_managed(self):
        self.assertFalse((self.repo / ".config/karabiner").exists())
        result = self.run_setup("--dry-run", "--links-only")
        self.assertNotIn("karabiner", result.stdout.lower())

    def test_node_provider_is_installed_and_checked_outside_fish(self):
        result = self.run_setup("--dry-run", "--no-shell")
        out = result.stdout.replace("\\ ", " ")
        self.assertIn("/bin/npm install --global --no-fund --no-audit neovim", out)
        # The startup check runs Neovim without fish's npm_config_prefix.
        self.assertIn("env -i HOME=", out)
        self.assertIn('provider#node#Require', out)
        vimrc = (self.repo / ".vimrc").read_text()
        self.assertIn("let g:node_host_prog = expand('$HOME/.node_modules/bin/neovim-node-host')", vimrc)
        setup = (self.repo / "setup-macos.sh").read_text()
        self.assertIn('export npm_config_prefix="$HOME/.node_modules"', setup)
        self.assertEqual(list(self.home.iterdir()), [])

    def test_machine_local_skip_list_leaves_apps_uninstalled(self):
        self.assertIn('cask "dropbox"', (self.repo / "Brewfile.apps").read_text())
        result = self.run_setup("--dry-run", "--no-shell")
        self.assertIn("env HOMEBREW_BUNDLE_CASK_SKIP= ", result.stdout)
        self.assertNotIn("Skipping apps", result.stdout)
        skip = self.home / ".config/dotfiles/skip-apps"
        skip.parent.mkdir(parents=True)
        skip.write_text("# not on this machine\ndropbox  # no cloud sync here\n\n  zen\n")
        result = self.run_setup("--dry-run", "--no-shell")
        self.assertIn("Skipping apps on this machine: dropbox zen", result.stdout)
        self.assertIn("env HOMEBREW_BUNDLE_CASK_SKIP=dropbox\\ zen ", result.stdout)
        self.assertIn("Brewfile.apps", result.stdout)
        result = self.run_setup("--dry-run", "--no-shell", "--no-apps")
        self.assertNotIn("Brewfile.apps", result.stdout)

    def test_pi_is_in_default_installation(self):
        entries = (self.repo / "Brewfile").read_text().splitlines()
        self.assertIn('brew "pi-coding-agent"', entries)
        result = self.run_setup("--dry-run", "--no-shell", "--no-apps")
        self.assertNotIn("Brewfile.apps", result.stdout)
        self.assertIn("/bin/pi --version", result.stdout)
        self.assertIn("for tool in pi gh", result.stdout.replace("\\ ", " "))
        self.assertEqual(list(self.home.iterdir()), [])

    def test_full_dry_run_has_no_side_effects(self):
        (self.home / ".vimrc").write_text("untouched")
        result = self.run_setup("--dry-run")
        self.assertIn("Brewfile.apps", result.stdout)
        self.assertIn("DOTFILES_NVIM_STAGE=plugins", result.stdout)
        self.assertIn("DOTFILES_NVIM_STAGE=editor", result.stdout)
        self.assertIn("gopls@latest", result.stdout)
        self.assertIn("cargo-nextest", result.stdout)
        self.assertEqual(list(self.home.iterdir()), [self.home / ".vimrc"])
        self.assertEqual((self.home / ".vimrc").read_text(), "untouched")
        self.assertFalse((self.repo / ".vim/pack").exists())

    @unittest.skipUnless(shutil.which("fish"), "fish not installed")
    def test_fish_starts_without_a_rust_env_or_machine_specific_ssh_key(self):
        self.run_setup("--links-only")
        (self.home / ".local/bin").mkdir(parents=True)
        (self.home / ".cargo/bin").mkdir(parents=True)
        env = dict(self.env, XDG_CONFIG_HOME=str(self.home / ".config"))
        # Start from an environment without compiler overrides, so the check
        # below sees only what the config itself sets.
        for key in ("LDFLAGS", "CPPFLAGS"):
            env.pop(key, None)
        env["PATH"] = os.pathsep.join(p for p in env["PATH"].split(os.pathsep) if "llvm" not in p)
        result = subprocess.run(
            [shutil.which("fish"), "-c",
             'false; fish_prompt; true; fish_prompt; fish_title; fish_title printf; '
             'test "$EDITOR" = nvim; and test "$GOBIN" = "$HOME/.local/bin"; '
             'and contains -- "$HOME/.local/bin" $PATH; '
             'and contains -- "$HOME/.cargo/bin" $PATH; '
             # No global compiler overrides: Apple's toolchain builds native code.
             'and not set -q LDFLAGS; and not set -q CPPFLAGS; '
             'and not string match -q "*llvm*" -- $PATH'],
            cwd=self.base, env=env, capture_output=True, text=True, timeout=15,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stderr, "")
        self.assertIn("|> ", result.stdout)
        self.assertFalse((self.home / ".ssh").exists())

    @unittest.skipUnless(shutil.which("nvim"), "Neovim not installed")
    def test_neovim_config_boots_and_initializes_minpac_on_first_call(self):
        self.run_setup("--links-only")
        autoload = self.repo / ".vim/pack/minpac/opt/minpac/autoload"
        autoload.mkdir(parents=True)
        # Autoload functions must not exist until PackInit calls minpac#init.
        # This catches the original exists('*minpac#init') bootstrap bug.
        (autoload / "minpac.vim").write_text("""
function! minpac#init(options) abort
  let g:minpac#opt = a:options
  let g:minpac#pluglist = {}
endfunction
function! minpac#add(name, ...) abort
  let g:minpac#pluglist[a:name] = get(a:000, 0, {})
endfunction
""")
        smoke = self.base / "smoke.lua"
        smoke.write_text("""
local ok, err = pcall(function()
  assert(vim.v.errmsg == '', vim.v.errmsg)
  vim.fn.PackInit()
  assert(vim.g['minpac#opt'].dir == vim.fn.expand('~/.vim'))
  assert(vim.tbl_count(vim.g['minpac#pluglist']) == 7)
  assert(vim.g['minpac#pluglist']['nvim-treesitter/nvim-treesitter'].branch == 'main')
  assert(#vim.g.dotfiles_treesitter_languages == 19)
  assert(#vim.g.coc_global_extensions == 10)
end)
if not ok then print(err); vim.cmd('cquit 1') else vim.cmd('qall!') end
""")
        env = dict(self.env, XDG_CONFIG_HOME=str(self.home / ".config"),
                   XDG_DATA_HOME=str(self.home / ".local/share"),
                   XDG_STATE_HOME=str(self.home / ".local/state"),
                   XDG_CACHE_HOME=str(self.home / ".cache"),
                   DOTFILES_TEST_SCRIPT=str(smoke))
        for key in ("NVIM_APPNAME", "VIMINIT", "EXINIT"):
            env.pop(key, None)
        result = subprocess.run(
            [shutil.which("nvim"), "--headless", "-i", "NONE",
             "--cmd", "let g:coc_start_at_startup = 0",
             "-c", "lua dofile(vim.env.DOTFILES_TEST_SCRIPT)"],
            env=env, capture_output=True, text=True, timeout=15,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    @unittest.skipUnless(shutil.which("nvim"), "Neovim not installed")
    def test_shady_rust_treesitter_links_load_through_linked_config(self):
        self.run_setup("--links-only")
        after = self.repo / ".vim/after/colors/shady.vim"
        for linked in (self.home / ".vim", self.home / ".config/nvim"):
            self.assertTrue((linked / "after/colors/shady.vim").samefile(after))
        # Stand-in for the minpac-installed Shady (pack/ is never copied):
        # only the groups the Rust links point at.
        shady = self.repo / ".vim/pack/minpac/start/shady.vim/colors/shady.vim"
        shady.parent.mkdir(parents=True)
        shady.write_text("hi clear\nset background=dark\nlet g:colors_name = 'shady'\n"
                         "hi Normal ctermfg=251\nhi Bright ctermfg=253\nhi Special ctermfg=109\n"
                         "hi link Alternative Special\nhi Function ctermfg=248\nhi Type ctermfg=109\n"
                         "hi link Label Alternative\n")
        smoke = self.base / "shady.lua"
        smoke.write_text("""
local want = { ['@module.rust'] = 'Normal', ['@type.rust'] = 'Normal',
  ['@variable.builtin.rust'] = 'Bright', ['@keyword.modifier.rust'] = 'Alternative',
  ['@attribute.rust'] = 'Function', ['@attribute.builtin.rust'] = 'Function',
  ['@type.go'] = 'Normal', ['@function.call.go'] = 'Normal',
  ['@punctuation.bracket.go'] = 'Normal', ['@constant.builtin.go'] = 'Constant',
  ['@character.printf'] = 'Special' }
-- @shady.* captures are nocombine copies of their target group.
local solo = { ['@shady.call.rust'] = 248, ['@shady.std_type.rust'] = 109,
  ['@shady.self.rust'] = 253, ['@shady.plain.rust'] = 251,
  ['@shady.label.go'] = 109, ['@shady.std_type.go'] = 109 }
local function links(expect, label)
  for group, target in pairs(want) do
    local got = vim.api.nvim_get_hl(0, { name = group, link = true }).link
    assert(got == (expect and target or nil), label .. ': ' .. group .. ' -> ' .. tostring(got))
  end
  for group, fg in pairs(solo) do
    local h = vim.api.nvim_get_hl(0, { name = group, link = false })
    local ok = expect and (h.ctermfg == fg and (h.cterm or {}).nocombine == true)
      or (not expect and next(h) == nil)
    assert(ok, label .. ': ' .. group .. ' ' .. vim.inspect(h))
  end
end
local ok, err = pcall(function()
  vim.o.background = 'dark'
  vim.cmd('colorscheme shady');   links(true, 'colorscheme shady')
  vim.o.background = 'light'
  vim.cmd('colorscheme exposed'); links(false, 'light exposed')
  vim.o.background = 'dark'
  vim.cmd('colorscheme exposed')
  assert(vim.g.colors_name == 'shady', 'exposed hands dark over to shady')
  links(true, 'exposed to dark')
end)
if not ok then print(err); vim.cmd('cquit 1') else vim.cmd('qall!') end
""")
        env = dict(self.env, XDG_CONFIG_HOME=str(self.home / ".config"),
                   XDG_DATA_HOME=str(self.home / ".local/share"),
                   XDG_STATE_HOME=str(self.home / ".local/state"),
                   XDG_CACHE_HOME=str(self.home / ".cache"),
                   DOTFILES_TEST_SCRIPT=str(smoke))
        for key in ("NVIM_APPNAME", "VIMINIT", "EXINIT"):
            env.pop(key, None)
        result = subprocess.run(
            [shutil.which("nvim"), "--headless", "-i", "NONE",
             "--cmd", "let g:coc_start_at_startup = 0",
             "-c", "lua dofile(vim.env.DOTFILES_TEST_SCRIPT)"],
            env=env, capture_output=True, text=True, timeout=15,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    @unittest.skipUnless(shutil.which("nvim"), "Neovim not installed")
    def test_shady_query_extensions_are_linked_and_parse(self):
        self.run_setup("--links-only")
        for lang in ("rust", "go"):
            query = self.repo / f".vim/after/queries/{lang}/highlights.scm"
            for linked in (self.home / ".vim", self.home / ".config/nvim"):
                self.assertTrue((linked / f"after/queries/{lang}/highlights.scm").samefile(query))
        # The parsers and base queries come from nvim-treesitter's install
        # directory, which only exists after a full setup.
        site = Path.home() / ".local/share/nvim/site"
        if not all((site / f"parser/{lang}.so").is_file() for lang in ("rust", "go")):
            self.skipTest("nvim-treesitter Rust/Go parsers not installed")
        smoke = self.base / "query.lua"
        smoke.write_text("""
local ok, err = pcall(function()
  vim.opt.runtimepath:append(vim.env.DOTFILES_TS_SITE)
  for lang, minimum in pairs({ rust = 10, go = 2 }) do
    local files = vim.treesitter.query.get_files(lang, 'highlights')
    assert(files[#files] == vim.fn.expand('~/.config/nvim/after/queries/' .. lang .. '/highlights.scm'),
      vim.inspect(files))
    local q = vim.treesitter.query.get(lang, 'highlights')
    local shady = vim.tbl_filter(function(c) return c:match('^shady%.') end, q.captures)
    assert(#shady >= minimum, lang .. ': ' .. vim.inspect(shady))
  end
end)
if not ok then print(err); vim.cmd('cquit 1') else vim.cmd('qall!') end
""")
        env = dict(self.env, XDG_CONFIG_HOME=str(self.home / ".config"),
                   XDG_DATA_HOME=str(self.home / ".local/share"),
                   XDG_STATE_HOME=str(self.home / ".local/state"),
                   XDG_CACHE_HOME=str(self.home / ".cache"),
                   DOTFILES_TEST_SCRIPT=str(smoke), DOTFILES_TS_SITE=str(site))
        for key in ("NVIM_APPNAME", "VIMINIT", "EXINIT"):
            env.pop(key, None)
        result = subprocess.run(
            [shutil.which("nvim"), "--headless", "-i", "NONE",
             "--cmd", "let g:coc_start_at_startup = 0",
             "-c", "lua dofile(vim.env.DOTFILES_TEST_SCRIPT)"],
            env=env, capture_output=True, text=True, timeout=15,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    @unittest.skipUnless(shutil.which("gopls"), "gopls not installed")
    def test_gopls_settings_match_installed_server_schema(self):
        # gopls emits raw control characters (tabs) inside doc strings.
        api = json.loads(subprocess.check_output(
            [shutil.which("gopls"), "api-json"], text=True, timeout=15), strict=False)
        # Strip whole-line comments only: "//" also occurs inside URL strings.
        settings = json.loads(re.sub(
            r"(?m)^\s*//[^\n]*", "", (self.repo / ".vim/coc-settings.json").read_text()))
        configured = settings["go.goplsOptions"]
        available = {option["Name"] for options in api["Options"].values()
                     for option in options}
        self.assertFalse(set(configured) - available)
        for key, section, field in (("analyses", "Analyzers", "Name"),
                                    ("hints", "Hints", "Name"),
                                    ("codelenses", "Lenses", "Lens")):
            supported = {entry[field] for entry in api[section]}
            self.assertFalse(set(configured[key]) - supported,
                             f"Unsupported gopls {key}: {set(configured[key]) - supported}")

    def test_unknown_option_and_help_do_not_change_home(self):
        self.run_setup("--unknown", success=False)
        self.run_setup("--help")
        self.assertEqual(list(self.home.iterdir()), [])

    def test_refuses_to_move_checkout_ancestor(self):
        # Simulate someone placing the checkout inside the old ~/.vim directory.
        old_vim = self.home / ".vim"
        old_vim.mkdir()
        nested_repo = old_vim / "dotfiles"
        shutil.move(str(self.repo), nested_repo)
        self.repo = nested_repo
        result = self.run_setup("--links-only", success=False)
        self.assertIn("Refusing to replace directory containing the checkout", result.stderr)
        self.assertTrue((nested_repo / "setup-macos.sh").exists())


if __name__ == "__main__":
    unittest.main()
