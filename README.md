# rounded-ui

Give the active Emacs minibuffer and single-window child frames rounded SVG
borders. Emacs still draws the text, completion candidates, and selection.
`rounded-ui` uses the existing windows and creates no extra frames.

![Rounded borders around the minibuffer and child frames](preview.png)

## Installation

Use graphical Emacs 31.1 or later with SVG support. All dependencies come
with Emacs. Add this to your `init.el` and evaluate it or restart Emacs.

```elisp
(use-package rounded-ui
  :if (version<= "31.1" emacs-version)
  :ensure nil
  :vc (:url "https://github.com/kn66/rounded-ui.git" :rev :newest)
  :demand t
  :config (rounded-ui-mode 1))
```

On first use, `package-vc` installs the latest commit from the repository's
default branch. To update, run `M-x package-vc-upgrade RET rounded-ui RET`
and restart Emacs.

Try `M-x` or `C-x C-f` to see the border. Ordinary echo area messages stay
unchanged. Run `M-x rounded-ui-mode` to toggle the mode.

## Rounded active tab

`rounded-ui-mode` rounds the selected tab whenever the tab bar is visible.
Run `M-x tab-bar-mode` to show or hide the bar. Use
`M-x rounded-ui-tab-bar-mode` to toggle only the rounded tab styling.
If you enable tab rounding separately before turning on `rounded-ui-mode`,
it stays on when you turn off `rounded-ui-mode`.

The selected tab uses the background of `tab-bar-tab` with a corner radius
of 35% of the frame's character height. If the background matches the tab
bar, the mode uses the default background or a subtle foreground tint.
Inactive tabs keep their theme's styling. Terminal frames stay unchanged.

## Balanced minibuffer

With Fido Vertical, Icomplete Vertical, or Vertico, one border surrounds the
candidate count, input line, and full list of visible candidates. The border
follows the minibuffer's height. If the window stays open at its original
height as you filter candidates, the sides extend through the empty space.
If the window shrinks, the border shrinks with it. The vertical edges use
the background of a narrow space in each margin. Emacs paints that background
over the full row height, even when candidates mix font sizes.

![Fido Vertical candidates with Marginalia annotations](fido.png)

Balanced spacing scales with the frame's line height. The vertical padding
and corner radius each use 35% of the line height. Horizontal padding uses
55%. At a line height of 22 px, this gives about 8 px above and below the
text, 12 px on either side, and an 8 px corner radius.

The top and bottom edges each occupy one line. Fido and Icomplete reserve
these two lines within the minibuffer height limit. When candidates or
annotations wrap and automatic resizing is enabled, `rounded-ui` can
temporarily raise the limit to half the frame height. If the list still
overflows, the bottom edge may be clipped. You can still scroll through
the candidates.

## Minimal child frames

The package that opens a child frame controls its width and horizontal
position. `rounded-ui` adds no gap between the candidate list and the
documentation popup. If you used `rounded-ui-gap` in an earlier version,
you can remove it from your configuration. Corfu and Vertico are optional.

![Corfu candidates and documentation in adjacent child frames](compact.png)

The side borders use the existing margins. On a side with no margin,
`rounded-ui` reserves one character column inside the frame. In narrow
windows, long candidates may be truncated and documentation may wrap
differently. Existing fringe widths stay intact so Corfu can display its
scrollbar and selection inside the border.

The corners use elliptical arcs with a default horizontal radius of 6 px.
Changing this radius leaves the top and bottom edges at 4 px each, or less
for small fonts. When the text fills the frame, the frame can grow by up to
8 px to keep the last line visible. Popups above the input line grow upward.
Vertically stacked popups shift only to accommodate the added border height.

## Customization

Run `M-x customize-group RET rounded-ui RET`. All dimensions are in pixels.

| Option or face | Default | Purpose |
| --- | --- | --- |
| `rounded-ui-radius` | `nil` | Minibuffer corner radius. Use `nil` to scale with line height. |
| `rounded-ui-padding` | `nil` | Horizontal padding inside the minibuffer border. Use `nil` for automatic spacing. |
| `rounded-ui-inset` | `nil` | Space outside the minibuffer border. Use `nil` for automatic spacing. |
| `rounded-ui-child-radius` | `6` | Horizontal corner radius for child frames, capped below one character width. |
| `rounded-ui-grow-child-frames` | `t` | Allow tightly fitted child frames to grow vertically to accommodate the border. |
| `rounded-ui-border` | Inherits `minibuffer-prompt` | The foreground color of this face sets the border color. |

If another package strictly manages frame geometry, set
`rounded-ui-grow-child-frames` to `nil` to preserve height and position.
The last line or bottom edge may then be clipped.

## Display limitations

- Minibuffer corners use a transparency mask. Child frame corners use the
  parent frame's background color, which may differ from text or translucent
  backgrounds behind the popup.
- Child frames use fixed-height SVG strips in the margins, so varying
  line heights can leave gaps. Custom completion overlays may also leave
  gaps in the minibuffer. The minibuffer adjusts the border position for fractions of a
  character width. Actual spacing varies with fonts and fringe widths.
  Fringes wider than 16 px can leave gaps in the top and bottom edges.
- In a child frame without a mode line, the bottom border stays at the
  window edge as documentation scrolls. The sides extend through any blank
  space at the end. This also applies when wrapped text fits exactly.
  A non-wrapping menu that fits exactly draws the border with its text so
  it can shrink to one row. An existing mode line takes priority, so the
  bottom edge may scroll with the text.
- If stacked popups exceed the available height, they may overlap near
  the top of the parent frame. Borders near frame edges may be clipped.

## Running the tests

From the repository root, start graphical Emacs with the test suite loaded.

```sh
emacs -Q -L . -l rounded-ui-test.el
```

Run `M-x ert RET ^rounded-ui- RET`. The tests send keystrokes to the
minibuffer and create temporary child frames.
