# rounded-ui

Add rounded SVG borders to Emacs. Choose either global mode or use both.

- `rounded-ui-mode` frames the active minibuffer and single-window popups
  such as Corfu. It also rounds the selected tab when the tab bar is visible.
- `rounded-ui-window-mode` draws an outline around each ordinary window.
  It reserves space for the outline outside the window.

![Rounded borders around the minibuffer and child frames](preview.png)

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

## Child frames

The package that opens a popup controls its width and horizontal position.
`rounded-ui-mode` uses the existing child frame and adds no gap between
adjacent popups. You can remove the old `rounded-ui-gap` setting.

![Corfu candidates and documentation in adjacent child frames](compact.png)

The border uses the existing margins. On a side without a margin, the
mode reserves one character column inside the frame. In narrow popups,
long candidates may be truncated and documentation may wrap differently.
Fringe widths stay intact so Corfu can display its scrollbar.

The corners use elliptical arcs. Changing their horizontal radius leaves
the top and bottom edges at 4 px each, or less for small fonts. When text
fills a popup, it can grow by up to 8 px to keep the last line visible.
Popups above the input grow upward. Stacked popups shift to make room for
the added border height.

If another package controls popup height and position, set
`rounded-ui-grow-child-frames` to `nil`. The last line or bottom edge may
then be clipped.

### Scrolling

In a popup without a mode line, the bottom border stays at the window
edge as documentation scrolls. The sides extend through blank space at
the end. This also applies when wrapped text fits exactly.

A non-wrapping menu that fits exactly draws the border with its text so
it can shrink to one row. An existing mode line takes priority, so the
bottom edge may scroll with the text.

## Rounded active tab

Run `M-x tab-bar-mode` to show or hide the tab bar. `rounded-ui-mode`
rounds the selected tab without changing the bar's visibility. Inactive
tabs and terminal frames keep their usual appearance.

The corner radius is 35% of the frame's character height. The selected
tab uses the background of `tab-bar-tab`. If it matches the tab bar, the
mode tries the default background, then a subtle foreground tint.

## Rounded windows

`rounded-ui-window-mode` draws a one-pixel outline around the header,
fringes, margins, line numbers, text and mode line. It leaves buffer
contents, overlays and cursor movement alone.

The mode widens the frame's internal border and dividers, leaving less
space for text. Disabling it releases all outline frames and restores the
previous border widths and face colors. It preserves changes you or a
theme made to these settings while the mode was active.

### Popups and window edges

Each outline uses four narrow child frames called strips. They reuse
their SVG images while you type or scroll. When a popup crosses an edge,
the mode splits the strip around it. Each window can display up to six
strips. If several popups require more, the shortest pieces are omitted.

### Frame reuse and memory

Each parent frame keeps a shared pool of up to six spare strips by
default. Emacs creates them one at a time while idle. Closing a window
or popup returns unused strips to the pool.

When you switch tabs, the mode reassigns outlines before redisplay.
It can retain up to 16 additional strips per parent frame for larger
saved layouts. The largest layout determines the reserve. Closing that
tab releases any excess strips.

On PGTK, initial setup and splits that exhaust the pool can take longer.
Input postpones the next allocation, but creating a frame can briefly
delay a keystroke.

To reduce memory use, choose one of these settings before enabling the mode.

- Set `rounded-ui-window-tab-cache-limit` to `0` to keep only the regular
  pool.
- Set `rounded-ui-window-prewarm-count` to `0` to disable both the pool
  and the tab reserve. Each window can still reuse its own popup fragments.

## Customization

Run `M-x customize-group RET rounded-ui RET`. Set window options before
enabling `rounded-ui-window-mode`. Dimensions are in pixels.

### Minibuffer and child frames

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-radius` | `nil` | Minibuffer corner radius |
| `rounded-ui-padding` | `nil` | Horizontal padding inside the border |
| `rounded-ui-inset` | `nil` | Space outside the minibuffer border |
| `rounded-ui-child-radius` | `6` | Horizontal popup corner radius |
| `rounded-ui-grow-child-frames` | `t` | Allow popups to grow vertically |

Set the first three options to `nil` for [automatic spacing](#spacing).
The popup radius stays below one character width.

### Window outlines

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-window-radius` | `12` | Corner radius, limited by space |
| `rounded-ui-window-padding-x` | `9` | Left and right padding |
| `rounded-ui-window-padding-y` | `11` | Top and bottom padding |
| `rounded-ui-window-gap` | `6` | Minimum gap between outlines |

Both padding values and the gap have a minimum of 3 px.

### Spare frames

| Option | Default | Effect |
| --- | --- | --- |
| `rounded-ui-window-prewarm-count` | `6` | Spare strips per parent frame |
| `rounded-ui-window-tab-cache-limit` | `16` | Extra strips for larger tabs |
| `rounded-ui-window-prewarm-delay` | `0.5` | Idle seconds before creation |
| `rounded-ui-window-prewarm-interval` | `0.2` | Minimum interval in seconds |

### Colors

| Face | Attribute | Inherited face or fallback |
| --- | --- | --- |
| `rounded-ui-border` | Foreground | `minibuffer-prompt` |
| `rounded-ui-window-border-active` | Foreground | `minibuffer-prompt` |
| `rounded-ui-window-border-inactive` | Foreground | Blend of default colors |
| `rounded-ui-window-background` | Background | `default` |

`rounded-ui-border` colors the minibuffer and popup borders. The inactive
window outline mixes 25% of the default foreground with 75% of the default
background. Set its foreground to override the blend. The background of
`rounded-ui-window-background` colors the outer border and dividers.

## Display limitations

- **Minibuffer.** Corners use a transparency mask. The mode compensates for
  fractional character widths, but spacing varies with fonts and fringe
  widths. Custom completion overlays can leave gaps.
- **Popup colors.** Corners use the parent frame's background color. It may
  differ from text or translucent backgrounds behind the popup.
- **Popup edges.** Fixed-height SVG strips can leave gaps when line heights
  vary. Fringes wider than 16 px can leave gaps at the top and bottom.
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
| [rounded-ui-window.el](rounded-ui-window.el) | Outlines and frame reuse |

## Running the tests

From the repository root, start graphical Emacs with the test suite loaded.

```sh
emacs -Q -L . -L test -l rounded-ui-test -l rounded-ui-window-test
```

Run `M-x ert RET ^rounded-ui- RET`. The tests send keystrokes to the
minibuffer and create temporary child frames. Some tests skip when the
frame is too small for the required window layout.
