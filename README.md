# egaf-org

Craft-style **120 FPS GPU Live Preview** for GNU Emacs `org-mode`, built on [`emacs-gfx/egaf`](https://github.com/emacs-gfx/egaf).

Edit your `.org` file natively on the left with full Emacs / Evil / Org keybindings while viewing a GPU-rendered Craft-inspired preview on the right — with **cursor-follow scroll sync**, **click-to-jump back to source**, **6 built-in themes inside a slide-over Settings drawer**, **cached `font-lock` syntax highlighting**, and **two-tier streaming for 10–50+ MB Org books**.

## Features

- **Side-by-Side Live Preview (`C-c v` / `M-x egaf-org-preview`)**: Opens a GPU preview split on the right while keeping keyboard focus in your `.org` buffer; press `C-c v` again to toggle off.
- **Cursor-Follow Scroll Sync (`f`)**: Moving point in `.org` highlights the active block with a crisp `2.5px` left indicator bar and smoothly scrolls it into view; clicking any preview block jumps straight back to that line in source.
- **Slide-Over Appearance & Settings Drawer (`,`)**: Keeps the top toolbar minimal while housing 6 curated skins, color mode (`Emacs` OKLCH / `Light` / `Dark`), cursor-follow toggle, outline toggle, and Properties display mode (`Compact` / `Expanded` / `Hidden`):
  - `craft` *(default)* — Centered `760px` warm paper sheet, restrained typography, airy `1.7` line height.
  - `bear` — Cozy `700px` notebook feel with Bear's signature crimson accent.
  - `notion` — Clean flush wiki canvas with balanced density.
  - `geek` — Obsidian-black & phosphor-green monospace terminal aesthetic.
  - `editorial` — Magazine / iA Writer long-form reading measure (`680px`, `1.78` leading).
  - `minimal` — Distraction-free flush layout (`820px`).
  - Extensible via `(egaf-org-define-skin 'my-skin ...)`.
- **Logseq-Style Headings & Full Org Block Coverage**:
  - Naturally wrapping headings with vector SDF fold chevrons, heading-proportional TODO capsules, graphical 3-bar priority signal badges (`A` / `B` / `C`), and inline `#tags`
  - Rich inline text (`*bold*`, `/italic/`, `~code~`, `+strike+`, clickable `[[links]]`, `<timestamps>`, Unicode-prettified `$math$`)
  - Syntax-highlighted code cards (`font-lock` cached, auto-folding > 24 lines) with **Copy**, **Run** (Org Babel), and **Source** jump
  - Flat Craft-style Org tables, interactive `[ ]` checkboxes, editorial quotes & Callouts (`[!TIP]` / `[!NOTE]` / `[!WARNING]`), local/remote images, Retina-scaled async LaTeX (`latex` + `dvipng`) previews, and structured Key-Value `:PROPERTIES:` drawers
- **Two-Tier Streaming for Massive Org Files**: Files over 512 KB automatically switch to fast C-level TOC indexing + on-demand 24 KB chunk parsing — opening 15 MB (~3,000 headings) in ~120 ms and 53 MB in ~250 ms.

## Quick Start

Install [`egfx`](https://github.com/emacs-gfx/egfx) and [`egaf`](https://github.com/emacs-gfx/egaf) first, then clone `egaf-org`:

```elisp
(add-to-list 'load-path "/path/to/egaf-org")
(autoload 'egaf-org-preview "egaf-org" nil t)
(autoload 'egaf-org-open "egaf-org" nil t)
(autoload 'egaf-org-sample "egaf-org" nil t)

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c v") #'egaf-org-preview))
```

Try the bundled showcase side-by-side immediately:

```text
M-x egaf-org-sample
```

## Keybindings (in `*egaf-org*`)

| Key | Action |
| --- | --- |
| `,` | Toggle slide-over Appearance & Settings drawer |
| `f` | Toggle cursor-follow scroll sync |
| `o` | Toggle left Outline (TOC) rail |
| `s` | Cycle skin (`Craft` → `Bear` → `Notion` → `Geek` → `Editorial` → `Minimal`) |
| `t` | Cycle color mode (`Emacs` → `Dark` → `Light`) |
| `/` | Filter blocks live |
| `[` / `]` | Previous / Next 24 KB chunk in streaming mode |
| `g` | Jump to source `.org` window |
| `r` | Re-parse source buffer / active chunk |
| `TAB` | Fold/unfold active heading |
| `ESC` | Close Settings drawer |

## Running Tests

```sh
make test
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
