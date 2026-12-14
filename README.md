# egaf-org

Craft-style **120 FPS GPU Live Preview** for GNU Emacs `org-mode`, built on [`emacs-gfx/egaf`](https://github.com/emacs-gfx/egaf).

Edit your `.org` file natively on the left with full Emacs / Evil / Org keybindings while viewing a Craft-inspired GPU-rendered preview on the right — complete with **cursor-follow scroll sync**, **click-to-jump back to source**, **hot-swappable skins**, and **1-click TODO/checkbox/Babel actions**.

## Features

- **Side-by-Side Live Preview (`C-c v` / `M-x egaf-org-preview`)**: Splits a Craft preview window on the right while keeping focus in your `.org` buffer; press `C-c v` again to toggle it off.
- **Cursor-Follow Scroll Sync (`f`)**: Moving point in `.org` highlights and smoothly scrolls the matching block into view in the preview; clicking any preview block jumps straight back to that exact line in source.
- **Hot-Swappable Skins (`s`)**:
  - `craft` *(default)* — Warm paper sheet (`760px`), restrained typography, hairline borders, airy `1.7` line height, zero color-box clutter.
  - `editorial` — Magazine / iA Writer reading measure (`680px`, `1.78` line height).
  - `minimal` — Distraction-free flush layout (`820px`).
  - Extensible via `(egaf-org-define-skin 'my-skin ...)`.
- **Host Emacs Theme Fusion (`t`)**: Defaults to `:palette 'emacs` (OKLCH host-theme synthesis with WCAG AA 4.5:1 legible accents), cycling `Emacs` → `Dark` → `Light`.
- **Full Org Block Coverage**:
  - Headings with vector SDF fold chevrons, clickable TODO micro-capsules, priority markers, and clean `#tag` typography
  - Rich inline paragraphs (`*bold*`, `/italic/`, `~code~`, `+strike+`, clickable `[[links]]`, `<timestamps>`, Unicode-prettified `$math$`)
  - Code block cards (auto-folding > 24 lines) with **Copy**, **Run** (Org Babel), and **Source** jump
  - Flat Craft-style Org tables (no nested scroll hijack)
  - Interactive `[ ]` checkbox lists, editorial quotes & Callouts (`[!TIP]` / `[!NOTE]` / `[!WARNING]`), local/remote images, and Retina-scaled async LaTeX (`latex` + `dvipng`) previews

## Quick Start

```elisp
(add-to-list 'load-path "/Users/chenyibin/Documents/prj/egaf-org")
(require 'egaf-org)

;; Bind `C-c v' in every org-mode buffer to toggle Side-by-Side Live Preview
(add-hook 'org-mode-hook #'egaf-org-mode)
```

Try the side-by-side Craft showcase immediately:

```text
M-x egaf-org-sample
```

## Keybindings (in `*egaf-org*`)

| Key | Action |
| --- | --- |
| `f` | Toggle cursor-follow scroll sync |
| `o` | Toggle left Outline (TOC) rail |
| `s` | Cycle skin (`Craft` → `Editorial` → `Minimal`) |
| `t` | Cycle palette (`Emacs` → `Dark` → `Light`) |
| `/` | Filter blocks live |
| `g` | Jump to source `.org` window |
| `r` | Force re-parse from source buffer |
| `TAB` | Fold/unfold active heading |

## Running Tests

```sh
make test
```
