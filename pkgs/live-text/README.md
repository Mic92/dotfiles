# live-text

OCR overlay for Wayland compositors such as umbriel and sway, similar to Live
Text on macOS.

live-text takes a screenshot or reads an image and finds the text, QR codes and
barcodes in it. You can then select and copy them in an overlay. You can also
draw on the screenshot and save it.

## Usage

```bash
# Capture full screen and show overlay
live-text

# Capture a specific output
live-text --output eDP-1

# Select a region first, then OCR just that region
live-text --region

# Pick a window, then OCR just that window
live-text --window

# OCR an existing image file
live-text screenshot.png

# Pipeline mode: read from stdin
grim - | live-text -
```

## Overlay Modes

The toolbar at the bottom lets you switch between four tools:

- **Select**: click or drag to select words, QR codes or barcodes
- **Arrow**: draw arrows
- **Rect**: draw rectangles
- **Text**: click to place text

Arrow, Rect and Text show a color palette in the toolbar.

## Keybindings

### Text Selection (Select mode)

| Key              | Action                                  |
| ---------------- | --------------------------------------- |
| Click word       | Select it (replaces previous selection) |
| Shift+click      | Toggle word in selection                |
| Drag             | Select all words in swept area          |
| Double-click     | Select entire line                      |
| Click empty area | Clear selection                         |

### Annotation (Arrow / Rect / Text modes)

| Key       | Action                             |
| --------- | ---------------------------------- |
| Drag      | Draw arrow or rectangle            |
| Click     | Place text cursor (Text mode)      |
| Enter     | Commit typed text                  |
| Backspace | Delete last character while typing |
| Escape    | Cancel current text input          |

### Zoom & Pan

| Key                 | Action                          |
| ------------------- | ------------------------------- |
| Scroll wheel        | Zoom in/out (centered on image) |
| Middle-click + drag | Pan the image                   |
| Ctrl+0              | Reset zoom to fit               |

### Context Menu

Right-click anywhere on the image to open a context menu with:

- Copy text / Copy text & close (when text is selected)
- Copy image / Save image
- Select all / Select line
- Open URL (when selected text or QR code contains a link)
- Undo / Redo (when annotations exist)
- Reset zoom (when zoomed in)

### Global

| Key          | Action                                               |
| ------------ | ---------------------------------------------------- |
| Ctrl+C       | Copy selected text/codes, or annotated image if none |
| Enter        | Copy selected text/codes, or annotated image if none |
| Ctrl+A       | Select all detected words and codes                  |
| Ctrl+S       | Save annotated screenshot to ~/Pictures/Screenshots/ |
| Ctrl+Z       | Undo last annotation                                 |
| Ctrl+Shift+Z | Redo last undone annotation                          |
| Ctrl+Y       | Redo last undone annotation                          |
| Escape       | Quit (confirms first if unsaved annotations exist)   |
