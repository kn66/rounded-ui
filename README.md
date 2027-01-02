# rounded-ui

Add rounded corners to Emacs windows, tabs, the minibuffer and completion popups.

![Rounded tabs, split windows and the active minibuffer](screenshots/reddit-minibuffer.png)

The preview uses a custom dark palette. Marginalia adds command descriptions
to the Fido Vertical candidates. See the [theme gallery](#theme-gallery)
for the same layout in Modus and Solarized.

## Installation

Use graphical Emacs 31.1 or later with SVG support. Emacs includes all
required dependencies. Corfu and Vertico are optional.

To enable both modes, add this to `init.el`, then evaluate it or restart Emacs.

```elisp
(use-package rounded-ui
  :if (version<= "31.1" emacs-version)
  :ensure nil
  :vc (:url "https://github.com/kn66/rounded-ui.git" :rev :newest)
  :demand t
  :config
  (rounded-ui-mode 1)
  (rounded-ui-window-mode 1))
```

Press `M-x` or `C-x C-f` to see the minibuffer border. To use just one mode,
omit the other mode's line from `:config`.

## Features

`rounded-ui-mode` rounds the active minibuffer, child frames and visible tabs.

- **Minibuffer** — One border surrounds the input and candidates in Fido
  Vertical, Icomplete Vertical and Vertico. Echo area messages stay unchanged.
- **Popups** — Corfu and company-box use their existing child frames.
- **Tabs** — Run `M-x tab-bar-mode` to show [rounded tabs](docs/usage.md#rounded-tabs).
  Every tab has a thin outline and keeps your theme's text and background colors.

![Corfu candidates and documentation in adjacent child frames](screenshots/compact.png)

`rounded-ui-window-mode` outlines regular and side windows and highlights
the active window. It keeps custom header and mode lines such as
doom-modeline and preserves indentation in agent-shell chats.

Toggle either mode with `M-x rounded-ui-mode` or `M-x rounded-ui-window-mode`.

See the [usage guide](docs/usage.md) for updates, compatibility and
[display limitations](docs/usage.md#display-limitations).

See [Contributing](CONTRIBUTING.md) for the source layout, tests and package checks.

## Customization

Run `M-x customize-group RET rounded-ui RET`. Set window options before
enabling `rounded-ui-window-mode`. Dimensions are in pixels.

### Minibuffer and child frames

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-radius` | `nil` | Minibuffer corner radius |
| `rounded-ui-padding` | `nil` | Horizontal padding inside the border |
| `rounded-ui-inset` | `nil` | Space outside the minibuffer border |
| `rounded-ui-child-radius` | `6` | Popup corner radius |
| `rounded-ui-grow-child-frames` | `t` | Allow popups to grow for margins and edges |

Set the first three options to `nil` for [automatic spacing](docs/usage.md#spacing).
The popup radius stays below one character width.

### Tabs

Tabs have four rounded corners by default. Set
`(setq rounded-ui-tab-corners 'top)` to round only the top corners.
Window spacing is independent of this setting.

### Window outlines

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-window-gap` | `6` | Frame padding and window gaps in pixels, or `nil` to keep existing settings |
| `rounded-ui-window-radius` | `12` | Corner radius, limited by space |
| `rounded-ui-header-line-radius` | `8` | Header line radius, capped at half its height |
| `rounded-ui-header-line-divider` | `t` | Draw a line between the header line and the buffer |
| `rounded-ui-mode-line-radius` | `8` | Mode line radius, capped at half its height |

Borders follow your theme. See [colors](docs/usage.md#colors) to customize the faces.

## Theme gallery

<details>
<summary>Compare Modus and Solarized in light and dark themes</summary>

Both modes are enabled in each screenshot. The borders use the theme's
colors. Select an image to see it at full size.

### Modus Operandi (light)

[![Fido Vertical with Modus Operandi](screenshots/modus-operandi-minibuffer.png)](screenshots/modus-operandi-minibuffer.png)

[![Corfu with Modus Operandi](screenshots/modus-operandi-corfu.png)](screenshots/modus-operandi-corfu.png)

### Modus Vivendi (dark)

[![Fido Vertical with Modus Vivendi](screenshots/modus-vivendi-minibuffer.png)](screenshots/modus-vivendi-minibuffer.png)

[![Corfu with Modus Vivendi](screenshots/modus-vivendi-corfu.png)](screenshots/modus-vivendi-corfu.png)

### Solarized Light

[![Fido Vertical with Solarized Light](screenshots/solarized-light-minibuffer.png)](screenshots/solarized-light-minibuffer.png)

[![Corfu with Solarized Light](screenshots/solarized-light-corfu.png)](screenshots/solarized-light-corfu.png)

### Solarized Dark

[![Fido Vertical with Solarized Dark](screenshots/solarized-dark-minibuffer.png)](screenshots/solarized-dark-minibuffer.png)

[![Corfu with Solarized Dark](screenshots/solarized-dark-corfu.png)](screenshots/solarized-dark-corfu.png)

</details>

## License

[GNU General Public License, version 3 or later](LICENSE).
