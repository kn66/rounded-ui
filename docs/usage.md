# Using rounded-ui

See the [README](../README.md) for installation and [customization](../README.md#customization).

## Installation and updates

Load `rounded-ui` to use either mode. If you install the package manually,
keep all four files together in a directory on your `load-path`.

On first use, `package-vc` installs the latest commit from the default
branch. To update, run `M-x package-vc-upgrade RET rounded-ui RET` and
restart Emacs.

## Minibuffer and completion

With Fido Vertical, Icomplete Vertical or Vertico, one border surrounds
the candidate count, input and visible candidates. Emacs still draws the
text and selection. The sides use the background of a narrow space in
each margin so the border follows rows of different heights.

![Fido Vertical candidates with Marginalia annotations](../screenshots/fido.png)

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

![Corfu completion popup in a split window with rounded tabs](../screenshots/reddit-corfu.png)

`rounded-ui-mode` keeps the popup's horizontal position and uses the
existing child frame. You can remove the old `rounded-ui-gap` setting.

![Corfu candidates and documentation in adjacent child frames](../screenshots/compact.png)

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

![Rounded borders around the minibuffer and child frames](../screenshots/preview.png)

</details>

## Rounded tabs

Run `M-x tab-bar-mode` to show or hide the tab bar. `rounded-ui-mode`
rounds all tabs without changing the bar's visibility. Terminal frames
keep their usual appearance.

By default, `rounded-ui-tab-corners` is `all`, which rounds all four
corners. To keep the bottom corners square, use
`(setq rounded-ui-tab-corners 'top)`. The corner radius is 35% of the
frame's character height. The tabs keep
the theme's text and background colors from `tab-bar-tab` and
`tab-bar-tab-inactive`.

The selected tab has a one-pixel outline in the foreground color of
`rounded-ui-window-border-active`. An inactive tab gets an outline only
when its background matches `tab-bar`. It uses
`rounded-ui-window-border-inactive`. Both [border colors](#colors) work
even when `rounded-ui-window-mode` is off.

With window outlines enabled and no frame padding, the window's top
border forms the selected tab's bottom edge. If you add padding or
disable window outlines, the selected tab draws its own bottom edge.
While the minibuffer has focus, the selected tab uses the inactive
window border color. Its text and background stay the same.

## Rounded windows

When the header line is free, `rounded-ui-window-mode` draws an SVG
edge with rounded corners at the top of the window. The bottom edge
appears only when the mode line is free. Each edge uses up to 20 pixels
of vertical space. Windows shorter than four lines skip these edges.

Side windows on all four sides of the frame use the same outlines. In a
fixed-width sidebar, allow two extra columns to keep the same text width.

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

The mode reserves one column on each side for vertical borders. If
either or both margins already use one column, the mode adds a second
column for the outer border. A zero-width overlay keeps the first
visible sign inside the border. When the right margin is shared, the
mode reads visible line-start overlays and copies their right-margin
signs into window-specific prefixes. It leaves the original overlays
unchanged.

A margin wider than one column disables both vertical borders.
The top and bottom decorations remain visible. Fringes sit
inside the borders so truncation arrows and fringe markers stay visible.
Vertical scroll bars stay outside the outline. The top and bottom
corners align with the side borders on either side of the window.
Disabling the mode releases the border columns and restores the original
fringe placement.

Rounded UI checks the margin widths at layout time. If another package
reuses the same one-column margins on both sides between redisplays,
the change is invisible to Rounded UI. For example, let `git-gutter-mode`
display its signs before enabling `rounded-ui-window-mode`.

The mode sets `line-prefix` only when it is empty and uses `wrap-prefix`
only when that is also empty. In Org buffers, the sides follow the
indentation from `org-indent-mode` and the block markers from `org-modern`
and `org-modern-indent`.

In `agent-shell-mode`, the borders follow indented messages, prompts and
wrapped lines. Rounded UI adds window-specific overlays to visible text
and leaves the transcript and chat overlays unchanged.

Windows showing the same buffer share their prefixes. They can have
different fringe widths. The mode skips the sides if a view has a
different character width or right margin width, or belongs to a popup.

The default `rounded-ui-window-gap` setting, `auto`, keeps 6 pixels
between windows and above the minibuffer. Frame padding is also 6 pixels
unless rounded tabs are visible. In that case, all four sides of the
frame lose their padding so the tabs meet the windows.

Set `(setq rounded-ui-window-gap 6)` to keep the same spacing with or
without tabs. Any nonnegative integer sets both frame padding and divider
widths in pixels. The internal border and dividers match the frame
background. The next redisplay updates
the spacing and mode lines together. Set the gap to `nil` to restore
the border and divider settings. Disabling the mode also restores the
widths and colors it still controls. Window outlines use no child frames
or idle timers.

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
