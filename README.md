# rounded-ui

Add rounded SVG borders to Emacs. Choose either global mode or use both.

- `rounded-ui-mode` frames the active minibuffer and popups such as
  Corfu and company-box. It also rounds all tabs when the tab bar is visible.
- `rounded-ui-window-mode` decorates ordinary windows with rounded edges.

![Rounded tabs, split windows and the active minibuffer](screenshots/reddit-minibuffer.png)

The preview uses a custom dark palette. See the [theme gallery](#theme-gallery)
for the same layout in Modus and Solarized.

## Installation

Use graphical Emacs 31.1 or later with SVG support. Emacs includes all
required dependencies. Corfu and Vertico are optional.

Add this to `init.el`, then evaluate it or restart Emacs.

```elisp
(use-package rounded-ui
  :if (version<= "31.1" emacs-version)
  :ensure nil
  :vc (:url "https://github.com/kn66/rounded-ui.git" :rev :newest)
  :demand t
  :config
  (rounded-ui-mode 1))
```

Press `M-x` or `C-x C-f` to see the minibuffer border. Ordinary echo area
messages stay unchanged. Run `M-x rounded-ui-mode` to toggle the mode.

To outline [ordinary windows](#rounded-windows) too, run
`M-x rounded-ui-window-mode`. To enable it at startup, add this form
after the `use-package` block.

```elisp
(with-eval-after-load 'rounded-ui
  (rounded-ui-window-mode 1))
```

On first use, `package-vc` installs the latest commit from the default
branch. To update, run `M-x package-vc-upgrade RET rounded-ui RET` and
restart Emacs.

## Minibuffer and completion

With Fido Vertical, Icomplete Vertical or Vertico, one border surrounds
the candidate count, input and visible candidates. Emacs still draws the
text and selection. The sides use the background of a narrow space in
each margin so the border follows rows of different heights.

![Fido Vertical candidates with Marginalia annotations](fido.png)

With automatic resizing enabled, Fido Vertical and Icomplete Vertical
keep the minibuffer height stable as you filter or move through the list.
Wrapped lines and larger fonts leave room for fewer candidates. If the
selected candidate alone exceeds the available space, its display is
shortened. Selecting it still returns the full text.

To adjust the height in Fido Vertical or Icomplete Vertical, set
`max-mini-window-height` to an integer. The total includes one line for
each of the top and bottom edges. The list also respects
`icomplete-prospects-height`. Vertico controls its own window height.

### Spacing

By default, the corner radius and vertical padding each use about 35% of
the line height. Horizontal padding uses 55%. With a 22 px line height,
that gives an 8 px radius, 8 px above and below the text and 12 px on
each side.

When both modes are active, the minibuffer uses the frame padding and
bottom divider set by `rounded-ui-window-gap`. Its border aligns with the
windows above it. Set `rounded-ui-inset` to a number to add a separate
inset. With `rounded-ui-window-gap` set to `nil`, the minibuffer keeps
its standalone spacing.

## Child frames

![Corfu completion popup in a split window with rounded tabs](screenshots/reddit-corfu.png)

`rounded-ui-mode` keeps the popup's horizontal position and uses the
existing child frame. You can remove the old `rounded-ui-gap` setting.

![Corfu candidates and documentation in adjacent child frames](compact.png)

Single-window popups reuse existing margins. For each missing margin,
the mode adds one column and widens the frame to keep the original text
width. If the extra width would cross the parent's right edge or overlap
another popup, the margins stay inside the original frame. Text can
then wrap or truncate.
Fringe widths stay intact so Corfu can display its scrollbar.
The vertical borders use the background of a one-pixel-wide character
in each margin. They follow the height of each row without adding space
between candidates.

Popups use the same circular corners as windows and the minibuffer.
The default 6 px radius needs 7 px at each edge. When text fills a popup,
the frame can grow by 14 px to keep the last line visible. Larger radii
need more space.
Popups above the input grow upward. Stacked popups shift to make room for
the added border height.

Set `rounded-ui-grow-child-frames` to `nil` to keep the original frame
size. Text may wrap and the last line or bottom edge may be clipped.

### Narrow side windows (experimental)

A popup with one full-height side window two to three columns wide on
the left or right can share a single outline. This includes the custom
company-box scrollbar. Both windows need free header and mode lines,
with no native vertical scrollbars or pixel divider. Other splits are
left alone.

The two windows share the top and bottom edges and use one-pixel outer
fringes. A two-column scrollbar borrows one pixel from the main window
to keep both text columns. The separator matches the popup background,
and the inactive mode line has no box so the bottom edge stays continuous.
These face changes are local to the popup frame. The outline stays in
place when filtering hides the scrollbar. A single-window popup that
clears both border margins can also use these edges if its fringes and
header and mode lines are free.

### Scrolling

In a popup without a mode line, the bottom border stays at the window
edge as documentation scrolls. The sides extend through blank space at
the end. This also applies when wrapped text fits exactly.

A non-wrapping menu that fits exactly draws the border with its text so
it can shrink to one row. An existing mode line takes priority, so the
bottom edge may scroll with the text.

<details>
<summary>Minibuffer and child frame with window outlines disabled</summary>

![Rounded borders around the minibuffer and child frames](preview.png)

</details>

## Rounded tabs

Run `M-x tab-bar-mode` to show or hide the tab bar. `rounded-ui-mode`
rounds all tabs without changing the bar's visibility. Terminal frames
keep their usual appearance.

The corner radius is 35% of the frame's character height. The selected
tab uses the background of `tab-bar-tab`. If it matches the tab bar, the
mode tries the default background, then a subtle foreground tint.
Inactive tabs use the background of `tab-bar-tab-inactive`. If it matches
the bar or the selected tab, the mode uses a subtle tint to keep the
tabs distinct.

## Rounded windows

When the header line is free, `rounded-ui-window-mode` draws an SVG
edge with rounded corners at the top of the window. The bottom edge
appears only when the mode line is free. Each edge uses up to 20 pixels
of vertical space. Side windows and very small windows skip these edges.

When a header line or mode line is present, the side borders curve
around its outer corners. A one-pixel separator divides the line from
the buffer. Both use the active or inactive window border color.
The mode keeps the buffer's `header-line-format` and `mode-line-format`
intact, including segment colors, images, and mouse bindings.
Custom mode lines such as doom-modeline and moody need no integration code.
Window-specific format parameters take precedence.

The mode line moves right-aligned fields inward to clear the corners.
When space is tight, repeated spaces display as one. If the original
line fits only without corners, the mode skips them for that redisplay.
Mode lines wider than the window and narrow header lines can still be
truncated. Set `rounded-ui-header-line-radius` or `rounded-ui-mode-line-radius` to
`nil` before enabling the mode to leave that line unchanged.

The sides use the same narrow spaces as the minibuffer. Each window
reserves one column on each side, leaving two fewer columns for text.
The fringes sit inside these margins so truncation arrows can appear
alongside the borders. The mode restores the margins and fringe placement
when disabled.

The mode sets `line-prefix` only when it is empty and uses `wrap-prefix`
only when that is also empty. In Org buffers, the sides follow the
indentation from `org-indent-mode` and the block markers from `org-modern`.
Windows showing the same buffer share their prefixes. They can have
different fringe widths. The mode skips the sides if a view has a
different character width or belongs to a popup or side window.

With `git-gutter-mode` or `diff-hl-margin-mode`, a one-column gutter
fits inside the border. The gutter keeps its column and the border adds
one more. This works on the left and with `diff-hl-side` set to `right`.
The mode leaves wider gutters, two-sided margins and other packages'
margins alone and skips the side borders in those cases.

The experimental `rounded-ui-window-gutter-modes` list names the
buffer-local modes eligible for this layout. Right-side markers must
use a one-column margin glyph in an overlay's `before-string` at the
start of a line. As you scroll, the mode restores the original line
prefixes outside the ranges needed by all windows showing the buffer.
Set the list to `nil` before enabling window outlines
to leave all existing margins alone.

The mode leaves 6 pixels of space inside all four edges of the frame,
between windows and above the minibuffer. The internal border and window
dividers match the frame background. Change the gap while the mode is
active with `(setq rounded-ui-window-gap 4)`. The next redisplay updates
the spacing and mode lines together. Set the gap to `nil` to restore
the border and divider settings. Disabling the mode also restores the
widths and colors it still controls. Window outlines use no child frames
or idle timers. Each window with a shared gutter uses one zero-width
overlay to keep markers inside the border on the first visible line.

## Theme gallery

Both modes are enabled in each screenshot. The borders use the theme's
colors. Select an image to see it at full size.

### Modus

| Modus Operandi (light) | Modus Vivendi (dark) |
| --- | --- |
| [![Fido Vertical with Modus Operandi](screenshots/modus-operandi-minibuffer.png)](screenshots/modus-operandi-minibuffer.png) | [![Fido Vertical with Modus Vivendi](screenshots/modus-vivendi-minibuffer.png)](screenshots/modus-vivendi-minibuffer.png) |
| [![Corfu with Modus Operandi](screenshots/modus-operandi-corfu.png)](screenshots/modus-operandi-corfu.png) | [![Corfu with Modus Vivendi](screenshots/modus-vivendi-corfu.png)](screenshots/modus-vivendi-corfu.png) |

### Solarized

| Solarized Light | Solarized Dark |
| --- | --- |
| [![Fido Vertical with Solarized Light](screenshots/solarized-light-minibuffer.png)](screenshots/solarized-light-minibuffer.png) | [![Fido Vertical with Solarized Dark](screenshots/solarized-dark-minibuffer.png)](screenshots/solarized-dark-minibuffer.png) |
| [![Corfu with Solarized Light](screenshots/solarized-light-corfu.png)](screenshots/solarized-light-corfu.png) | [![Corfu with Solarized Dark](screenshots/solarized-dark-corfu.png)](screenshots/solarized-dark-corfu.png) |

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

Set the first three options to `nil` for [automatic spacing](#spacing).
The popup radius stays below one character width.

### Window outlines

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-window-gap` | `6` | Frame padding and window gaps in pixels, or `nil` to keep existing settings |
| `rounded-ui-window-radius` | `12` | Corner radius, limited by space |
| `rounded-ui-header-line-radius` | `8` | Header line radius, capped at half its height |
| `rounded-ui-mode-line-radius` | `8` | Mode line radius, capped at half its height |

### Colors

| Face | Attribute | Inherited face or fallback |
| --- | --- | --- |
| `rounded-ui-border` | Foreground | `minibuffer-prompt` |
| `rounded-ui-window-border-active` | Foreground | `minibuffer-prompt` |
| `rounded-ui-window-side` | Foreground | Current window border color |
| `rounded-ui-window-border-inactive` | Foreground | Blend of default colors |

`rounded-ui-border` colors the minibuffer and popup borders. The inactive
window outline mixes 25% of the default foreground with 75% of the default
background. The vertical rules follow each window's border color, even when two
windows show the same buffer. Set
`rounded-ui-window-side` to give the vertical rules a separate foreground.

## Display limitations

- **Minibuffer.** Corners use a transparency mask. The mode compensates for
  fractional character widths, but spacing varies with fonts and fringe
  widths. Custom completion overlays can leave gaps.
- **Popup colors.** Corners use the parent frame's background color. It may
  differ from text or translucent backgrounds behind the popup.
- **Popup edges.** Fringes wider than 16 px can leave gaps at the top
  and bottom.
- **Popup placement.** Stacked popups can overlap near the top of the parent
  frame if they exceed its height. Borders near frame edges may be clipped.

## Source files

Load `rounded-ui` to use either mode. If you install the package manually,
keep all four files together in a directory on your `load-path`.

| File | Responsibility |
| --- | --- |
| [rounded-ui.el](rounded-ui.el) | Global modes, minibuffers and popups |
| [rounded-ui-render.el](rounded-ui-render.el) | SVG borders and margins |
| [rounded-ui-tab.el](rounded-ui-tab.el) | Tab sizing and decoration |
| [rounded-ui-window.el](rounded-ui-window.el) | SVG edges and margin rules |

## Running the tests

From the repository root, start graphical Emacs with the test suite loaded.

```sh
emacs -Q -L . -L test -l rounded-ui-test -l rounded-ui-window-test
```

Run `M-x ert RET ^rounded-ui- RET`. The tests send keystrokes to the
minibuffer and create temporary child frames. Some tests skip when the
frame is too small for the required window layout.

## Package checks

The four libraries form one package.  The directory settings tell
[package-lint](https://github.com/purcell/package-lint) to read the
dependencies and package prefix from `rounded-ui.el`.  With package-lint
installed, run these checks from the repository root.

```sh
emacs -Q --batch -l package -f package-initialize -l package-lint \
  --eval '(setq package-lint-main-file "rounded-ui.el")' \
  -f package-lint-batch-and-exit rounded-ui*.el
emacs -Q --batch -L . -l checkdoc \
  --eval "(mapc #'checkdoc-file (file-expand-wildcards \"rounded-ui*.el\"))"
```

## License

[GNU General Public License, version 3 or later](LICENSE).
