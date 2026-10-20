# Exposed — the light counterpart to Shady

**Exposed** keeps Shady's restrained hierarchy, but makes every text role
readable on light surfaces: white paper, neutral gray chrome, dark gray syntax,
muted teal types/identifiers, green numbers/additions, and maroon errors/removals.
Warnings use dark olive rather than unreadable pale yellow.

All four palettes are called **exposed**:

| Tool | Theme artifact | Automatic light/dark selection |
| --- | --- | --- |
| Neovim | `.vim/colors/exposed.vim` | Native `background` detection/reload → Exposed / Shady |
| Ghostty | `.config/ghostty/themes/exposed` | `theme = light:exposed,dark:shady` |
| Pi | `.pi/agent/themes/exposed.json` (`name: exposed`) | `theme: exposed/shady` (light first) |
| Herdr | `.config/herdr/themes/exposed.toml` | Native `[theme.custom.light]` / `[theme.custom.dark]` |

**Herdr naming limitation:** 0.9.3 only accepts built-in theme names. It cannot
register an `exposed` selector entry. The Exposed file is the named custom
palette; its 19 colors are generated into the supported light override table.
`light_name = "one-light"` and `dark_name = "vesper"` are internal bases only,
with every color overridden. Setting either name to `exposed` would cause a
warning and fallback, not install the requested theme. No unsupported key or
background switching daemon is used.

## Appearance switching

Ghostty follows the desktop's **Light / Dark / Auto** appearance. Herdr,
Neovim (0.11+), and Pi receive the terminal's light/dark notifications and
reported colors. This keeps nested sessions aligned with their host, including
over SSH when the terminal path forwards the protocol. There is no periodic
`defaults` subprocess or macOS-only timer in the editor.

- Ghostty: native light/dark theme pair, `window-theme = auto`.
- Herdr: `auto_switch = true`, complete light and dark custom tables.
- Pi: save `"theme": "exposed/shady"` in **user** settings, preserving other
  preferences. Themes themselves have explicit `appearance` metadata. Inside
  Herdr, install the [appearance retry extension](../../.pi/README.md#live-switching-inside-herdr)
  to handle the notification/palette ordering race described below.
- Neovim: local theme entrypoints honor `background` rather than forcing the
  old appearance back when Neovim reloads on a terminal update. The upstream
  Shady plugin is not edited. CoC overrides belong to the theme, not late,
  dark-only `.vimrc` commands. Embedded terminal ANSI palettes switch too.

The installed config files already link into this checkout. Herdr and Ghostty
were live-reloaded without changing system preferences or taking focus. New
Pi sessions use the automatic pair. **Run `/reload` in an existing Pi session**
to load the newly added theme and saved automatic selection. Reload `.vimrc`
or restart an existing Neovim session once to load its new entrypoints.

**Herdr 0.9.3 timing workaround:** Herdr forwards Mode 2031 to child panes before
its asynchronous host-color refresh finishes. Pi 1.0.4 prefers the reported OSC
background over the light/dark notification, so its immediate query can read the
old background and leave the old theme active. `/reload` appeared to fix this
because it queried again after the colors settled.

`.pi/agent/extensions/appearance-sync.ts` observes terminal metadata only in
interactive Pi sessions inside Herdr. It replays just the appearance report at
250 ms and 1 s, letting Pi's **native** controller re-query refreshed colors.
A newer report cancels older retries. It does not poll macOS, reload Pi, call
models, write settings, force a theme, consume keystrokes, or replay pasted text.
Static/manual themes remain static; RPC/print/direct-terminal sessions are
untouched. Resources are removed on shutdown/reload/session replacement. This
is a bounded local-path workaround, not a guarantee for arbitrarily delayed or
stripped notifications. After installing the extension, **one `/reload`** loads
it; subsequent light/dark changes require no reload.

If appearance notifications are stripped by another multiplexer or an old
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
**affected terminal or Herdr pane**:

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
and note whether the problem affects a plain shell, Herdr, Neovim, or Pi, and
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
- Herdr's complete light palette: all foreground/border tokens checked against
  six surfaces (78 combinations), minimum **4.81:1**. Native status symbols and
  text remain enabled; warning/attention/completion do not depend on color alone.
- Neovim: all resolved, visible highlights in the installed configuration are
  audited in GUI RGB and cterm, after light → dark → light reload. This includes
  syntax, Tree-sitter/semantic tokens, diagnostics, popup selection, searching,
  diffs, Markdown, CoC floats/lists/hints, line numbers, and separators.
  Underlines/undercurls also meet **3:1**. CoC's deliberately invisible cursor
  utility is excluded because it renders no text.
- All 16 Exposed ANSI foregrounds, cursor text, and selection text are checked.
- Ghostty uses **`minimum-contrast = 1`** to preserve exact palette and application
  colors, matching Kitty rather than recoloring Shady's darker colors. Backgrounds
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
`generate.py` also expands the upstream Shady language/plugin aliases and merges
only the Herdr theme region, preserving unrelated settings. The dark Herdr
palette is kept in `../herdr/themes/shady.toml`.

```sh
python3 .config/exposed/generate.py
python3 .config/exposed/generate.py --check
python3 .config/exposed/validate.py
PI_PACKAGE="$(brew --prefix pi-coding-agent)/libexec/lib/node_modules/@earendil-works/pi-coding-agent"
PI_OFFLINE=1 node .pi/scripts/validate-exposed.mjs "$PI_PACKAGE" --installed
PI_OFFLINE=1 node .pi/scripts/validate-shady.mjs "$PI_PACKAGE" --installed --nvim
python3 .config/herdr/tests/validate-shady.py
```

The validators use the real Ghostty/Herdr config parsers, installed Pi
schema/renderer/resource discovery/export, and the actual Neovim configuration.
Negative controls reject missing Pi roles and pale text on white. The generation
check catches palette drift between tools. `--preview` prints an actual Pi
Markdown render. Tested versions: **Neovim 0.12.5, Ghostty 1.3.1, Pi 1.0.4,
Herdr client/server 0.9.3**. Version/API changes need a reviewed audit update.

### Native live switching regression

```sh
python3 .config/exposed/terminal-switching.py
```

This exercises real Neovim and Pi TUIs in isolated PTYs, answers terminal color
queries, and sends light → dark → light Mode 2031 notifications. It verifies
automatic Exposed → Shady → Exposed, not just a theme-name resolver or a manual
`colorscheme` command. No model is called, system setting is changed, or input
sent to the user's actual terminal. Run it as a background task in Pi.

The direct-PTY test does **not** exercise a multiplexer. For the actual Herdr
client/server → Pi path, use the additional regression:

```sh
node .pi/scripts/validate-appearance-sync.mjs
python3 .config/exposed/herdr-switching.py --expect-stale
python3 .config/exposed/herdr-switching.py --extension .pi/agent/extensions/appearance-sync.ts
python3 .config/exposed/herdr-switching.py --extension .pi/agent/extensions/appearance-sync.ts --fixed-theme shady
```

Run the Herdr regressions as background tasks. Each creates a **private named
Herdr session** under temporary config/state/agent directories and shuts down
only that session. The emulated host sends exactly one report per transition,
with OSC replies delayed by 80 ms. The negative control reproduces stale Exposed
in dark mode without the extension; the positive control verifies
Exposed → Shady → Exposed without reload, unchanged saved automatic selection,
and a manual CLI theme that stays fixed. The offline Node test covers bounded
retries, debounce, fragmented reports, paste/input preservation, and cleanup
(Node 22.18+ for native TypeScript stripping). No system preference, user pane,
focus, trust record, credentials, or model API is used or changed.

### Actual Pi-in-Herdr session

Use the [existing isolated fixture setup](../herdr/README.md#repeatable-real-pi-in-herdr-session),
but link **both** user theme files into the temporary agent directory, set its
`theme` to **`exposed/shady`**, and add `THEME_SESSION_THEME=exposed` to the pane
command. **Omit `--use-theme shady`** so this test exercises native automatic
selection. Run while the host is in light mode. The fixture is explicitly loaded,
uses a deterministic offline provider, and only edits its guarded temporary file.

After its `completed.json` appears:

```sh
python3 .config/exposed/validate.py --run-dir "$RUN"
```

The completed live test automatically selected Exposed and exercised a real
read, edit/diff, deliberate failed tool, Markdown/code/link, and simulated
attention. Actual VT colors were read back through Herdr; official Pi integration
reported idle → working → simulated blocked → working → settled. Settled is
`idle` when completion has been seen and `done` when unseen, not a failure.
No approval was requested or granted, and caller focus was preserved. Close
only the temporary pane created for the fixture; never the user's session.
