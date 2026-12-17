# Exposed — the light counterpart to Shady

**Exposed** keeps Shady's restrained hierarchy, but makes every text role
readable on light surfaces: white paper, neutral gray chrome, dark gray syntax,
muted teal types/identifiers, green numbers/additions, and maroon errors/removals.
Warnings use dark olive rather than unreadable pale yellow.

All three palettes are called **exposed**:

| Tool | Theme artifact | Automatic light/dark selection |
| --- | --- | --- |
| Neovim | `.vim/colors/exposed.vim` | Native `background` detection/reload → Exposed / Shady |
| Ghostty | `.config/ghostty/themes/exposed` | `theme = light:exposed,dark:shady` |
| Pi | `.pi/agent/themes/exposed.json` (`name: exposed`) | `theme: exposed/shady` (light first) |

## Appearance switching

Ghostty follows the desktop's **Light / Dark / Auto** appearance. Neovim
(0.11+) and Pi receive the terminal's light/dark notifications and
reported colors. This keeps nested sessions aligned with their host, including
over SSH when the terminal path forwards the protocol. There is no periodic
`defaults` subprocess or macOS-only timer in the editor.

- Ghostty: native light/dark theme pair, `window-theme = auto`.
- Pi: save `"theme": "exposed/shady"` in **user** settings, preserving other
  preferences. Themes themselves have explicit `appearance` metadata.
- Neovim: local theme entrypoints honor `background` rather than forcing the
  old appearance back when Neovim reloads on a terminal update. The upstream
  Shady plugin is not edited. CoC overrides belong to the theme, not late,
  dark-only `.vimrc` commands. Embedded terminal ANSI palettes switch too.

The installed config files already link into this checkout. Ghostty was
live-reloaded without changing system preferences or taking focus. New
Pi sessions use the automatic pair. **Run `/reload` in an existing Pi session**
to load the newly added theme and saved automatic selection. Reload `.vimrc`
or restart an existing Neovim session once to load its new entrypoints.

If appearance notifications are stripped by a multiplexer or an old
terminal, live switching cannot be guaranteed by a color file. Use a supported
terminal path; Pi falls back to `COLORFGBG`, then dark if no appearance is
reported. Neovim GUIs must report their background. Headless Neovim has no
system terminal to query; tests set `background` explicitly.

For explicit preview (not automatic mode):

```sh
nvim --cmd 'set background=light' '+colorscheme exposed'
pi --use-theme exposed
```

Preview Exposed in a light terminal: Pi's unstyled text and the pane canvas
still use the host terminal defaults.

## Diagnosing Ghostty colour loss

While the problem is visible, **before reloading settings**, run this in the
**affected terminal**:

```sh
python3 ~/.config/ghostty/check-colours.py --json
```

This makes read-only OSC foreground/background/ANSI queries and an appearance
query, then compares the replies with the configured Exposed or Shady palette.
It restores terminal input settings even on interruption or timeout. It does
not set colours, enable appearance notifications, reload apps, change system
preferences, or run in the background. Python 3.9+ on macOS/Linux is required.

If appearance reporting itself is wrong or unavailable, specify the actual
mode with `--theme exposed` (light) or `--theme shady` (dark). Exit status 0 means
all 18 reported colours match; 1 means mismatched/missing colours; 2 means the
terminal could not be queried or the expected appearance could not be selected.

A passing report does **not** prove the screen is rendering correctly: TUIs
can paint explicit truecolour backgrounds/text independently of Ghostty's
palette, and reported colours do not measure rendered pixels. Keep a screenshot
and note whether the problem affects a plain shell, Neovim, or Pi, and
whether the switch came from macOS Appearance or an application's theme menu.
This distinction is needed before choosing a terminal or application fix.

The diagnostic's offline tests use only private PTYs:

```sh
PYTHONDONTWRITEBYTECODE=1 python3 -m unittest discover -s ~/.config/ghostty/tests -v
```

## Contrast contract

The guarantee is **test-enforced contrast for theme-controlled text on the
configured opaque surfaces**, not a promise about arbitrary application output,
future plugins, emoji/images, visual impairments, or a terminal whose palette
or opacity has been overridden.

- Every Exposed Pi foreground role, including comments, muted hints, thinking
  text, fences, and border glyphs: **≥4.5:1** on all six configured surfaces.
  The minimum is **4.81:1**, with 576 pairs checked across truecolor and 256color.
- Neovim: all resolved, visible highlights in the installed configuration are
  audited in GUI RGB and cterm, after light → dark → light reload. This includes
  syntax, Tree-sitter/semantic tokens, diagnostics, popup selection, searching,
  diffs, Markdown, CoC floats/lists/hints, line numbers, and separators.
  Underlines/undercurls also meet **3:1**. CoC's deliberately invisible cursor
  utility is excluded because it renders no text.
- All 16 Exposed ANSI foregrounds, cursor text, and selection text are checked.
- Ghostty uses **`minimum-contrast = 1`** to preserve exact palette and application
  colors, as kitty did, rather than recoloring Shady's darker colors. Backgrounds
  remain opaque; unfocused panes are not faded. Arbitrary terminal text is not
  guaranteed to meet Exposed's audited contrast floor.

The palette uses exact **extended xterm indices (16–255)** with corresponding
RGB colors, so light-mode 256color conversion cannot silently lower contrast.
The ANSI palette's “white” entries are intentionally dark grays on light paper.
CoC's built-in fixed Gruvbox ANSI matrix is replaced with readable foregrounds
on light tints, including otherwise invisible same-color pairs. Arbitrary new
plugin colors are not silently recolored: rerun the live-highlight audit after
plugin updates. The original Shady source is retained, not falsely claimed to
meet Exposed's text contrast floor.

### Palette

| Role | Exposed color |
| --- | --- |
| Paper / panels / selection | `#ffffff` / `#eeeeee` / `#dadada` |
| Body / keywords / headings | `#303030` / `#1c1c1c` / `#080808` |
| Comments / secondary syntax | `#585858` / `#444444` |
| Types / identifiers | `#005f5f` |
| Numbers / success / additions | `#005f00` |
| Errors / attention / removals | `#87005f` |
| Failed-tool surface | `#ffd7d7` |
| Warning / working | `#5f5f00` |
| Links / notifications / completion | `#005f87` |

## Source of truth and validation

Edit **`palette.json`**, then regenerate. Do not hand-edit generated themes.
`generate.py` also expands the upstream Shady language/plugin aliases.

```sh
python3 .config/exposed/generate.py
python3 .config/exposed/generate.py --check
python3 .config/exposed/validate.py
PI_PACKAGE="$(brew --prefix pi-coding-agent)/libexec/lib/node_modules/@earendil-works/pi-coding-agent"
PI_OFFLINE=1 node .pi/scripts/validate-exposed.mjs "$PI_PACKAGE" --installed
PI_OFFLINE=1 node .pi/scripts/validate-shady.mjs "$PI_PACKAGE" --installed --nvim
```

The validators use the real Ghostty config parser, installed Pi
schema/renderer/resource discovery/export, and the actual Neovim configuration.
Negative controls reject missing Pi roles and pale text on white. The generation
check catches palette drift between tools. `--preview` prints an actual Pi
Markdown render. Tested versions: **Neovim 0.12.5, Ghostty 1.3.1, Pi 1.0.4**. Version/API changes need a reviewed audit update.

### Native live switching regression

```sh
python3 .config/exposed/terminal-switching.py
```

This exercises real Neovim and Pi TUIs in isolated PTYs, answers terminal color
queries, and sends light → dark → light Mode 2031 notifications. It verifies
automatic Exposed → Shady → Exposed, not just a theme-name resolver or a manual
`colorscheme` command. No model is called, system setting is changed, or input
sent to the user's actual terminal. Run it as a background task in Pi.

The direct-PTY test does **not** exercise a multiplexer.
