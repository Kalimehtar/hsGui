# HsGUI

HsGUI is an imperative widget toolkit. A program builds a tree of widgets, the toolkit measures and places them, draws into a software buffer, and shows that buffer in a native window. Windows is drawn through GDI. Linux is drawn by a Wayland client written in Haskell. If that client cannot connect, the same buffer is shown through the X11 protocol. Fonts come from TrueType files. The toolkit does not link GTK, FreeType, libpng, zlib, libX11, or the system Wayland libraries.

Widgets are values of type `Widget`. Almost every operation is `IO`: read some text, append a page, register a click handler. Call them on the UI thread. From another thread, enqueue the work with `post`.

## Build

The library is tested with GHC 9.10.3. A program depends on `hsgui`, `base`, and usually `text`:

```cabal
executable my-app
  main-is: Main.hs
  build-depends:
      base
    , hsgui
    , text
  ghc-options: -threaded
```

On Windows the library also uses the `Win32` package and `comdlg32`. On Linux it talks to Wayland directly, and to an X server over the X11 protocol when Wayland is unavailable. Other operating systems are rejected at compile time.

`cabal build all` in the repository builds the library, the demos, and the tests. The demos are `cabal run hsgui-demo` (a calculator), `cabal run hsgui-editor` (a text view in closable tabs), `cabal run hsgui-tree` (a small hierarchy), and `cabal run hsgui-table` (a table with a choice form).

The library is compiled with `OverloadedStrings`, so its own sources treat `"..."` as `Text`. A program that does not enable that extension builds text with `Data.Text.pack`.

## A window

```haskell
module Main where

import qualified Data.Text as T
import GUI (run)
import qualified GUI.Widget.Label as Label
import qualified GUI.Widget.Window as Window

main :: IO ()
main = run $ do
  w <- Window.new (T.pack "Hello")
  label <- Label.new (T.pack "HsGUI")
  Window.setChild w label
  Window.setDefaultSize w 320 200
  Window.present w
```

`run` loads a default font, prepares the backend, runs the action above, and then enters the event loop. The action must return. The loop keeps the process alive until `quit`.

`Window.new` takes the title. `setChild` replaces the window's single child. `setDefaultSize` is the client size in logical pixels, before the window frame is added. `present` shows the window and moves focus to the first focusable widget.

`onCloseRequest` runs when the user asks to close the window. The handler returns `True` to keep the window open. With no handler, the request is accepted. `requestClose` asks for the same close from code. `setTitle` changes the title of a window that is already open.

`quit` ends the event loop. Call it from a button or from `post`, not instead of returning from `run`.

## Other threads

Widget calls belong on the UI thread. `post` appends an `IO` action to a queue and returns immediately. The window later runs the queued actions, in order, on the UI thread:

```haskell
GUI.post $ Label.setText label (T.pack "done")
```

An `IOException` inside a posted action is discarded. Any other exception leaves the action. Posting from a posted action does not run nested: the new action waits for the next wake-up.

## Layout

`GUI.Widget.Box` lines children up on one axis. The second argument of `new` is the gap, in logical pixels:

```haskell
row <- Box.new Horizontal 8
Box.append row label
Box.append row button
```

`Orientation` is `Horizontal` or `Vertical`. `append` adds the child at the end.

A window gives its one child the whole content rectangle, inset by the window padding. Extra space inside a box goes to children marked with `setHExpand` or `setVExpand` from `GUI.Widget`. The flag matches the box axis: a vertical box distributes spare height to children with `setVExpand True`. Several expanding children share that spare space. A child without the flag keeps its natural size.

`setHAlign` and `setVAlign` choose `AlignFill`, `AlignStart`, `AlignCenter`, or `AlignEnd`. The default is `AlignFill`, which stretches the child across the cross axis.

`GUI.Widget.Grid` lays children out in columns and rows. The first argument of `new` is the gap between columns, and the second is the gap between rows:

```haskell
grid <- Grid.new 6 6
Grid.attach grid display 0 0 4 1
Grid.attach grid button 0 1 1 1
```

`attach` sets the column, the row, and the span in cells. Counting starts at zero. A span below one cell becomes one. The grid covers every column and row from zero through the last occupied cell.

A column's width comes from the children that occupy it. A child that spans several columns grows them when their sum, including gaps, is shorter than the child; the extra is split evenly. Row heights work the same way. Once the grid's width is known, a child's height is measured from the width of its cells.

Spare width goes to columns that contain a child with `setHExpand True`. A child that spans several columns marks each of them. Spare height goes to rows with `setVExpand`. `setColumnHomogeneous True` makes every column as wide as the widest and splits spare space across all columns. `setRowHomogeneous` does the same for rows.

Inside a cell, `setHAlign` and `setVAlign` place the child. `AlignFill` makes the child fill the cell.

`setVisible False` hides a widget. It is not drawn and does not receive clicks. `setSensitive False` leaves it visible and ignores input. `setCanFocus` decides whether Tab may land on it. Buttons, entries, text views, and trees start focusable. Labels do not.

`getParent` and `getChildren` walk the widget tree. They are the widget's parent and children, not a row in `GUI.Widget.Tree`.

## Label

```haskell
label <- Label.new (T.pack "Name")
Label.setText label (T.pack "Name:")
text <- Label.getText label
```

A label does not take the keyboard.

## Button

```haskell
button <- Button.new (T.pack "OK")
Button.onClicked button $ GUI.quit
Button.setText button (T.pack "Close")
```

A click or Enter or Space while the button is focused runs every `onClicked` handler, in the order they were added. `setCanFocus button False` leaves the button clickable and keeps Tab on the text fields, which is what the calculator demo does.

## Entry

An entry is one line of text.

```haskell
entry <- Entry.new (T.pack "")
Entry.setPlaceholder entry (T.pack "search")
Entry.onChanged entry $ \text -> Label.setText label text
Entry.onActivate entry $ GUI.quit
Entry.onComplete entry $ pure ()
```

`new` places the caret at the end. `setText` replaces the line and drops the undo history. `setCaret` and `getCaret` use a character index clamped to the text. `onChanged` receives the whole line after an edit. Enter runs `onActivate`. Tab runs `onComplete` when at least one such handler is registered; otherwise Tab moves focus. Ctrl+Z restores the previous line and caret. The entry does not copy to the clipboard. A key the entry does not handle is offered to `onIdleKey`; the first handler that returns true takes it.

## Combo box

`GUI.Widget.Combo` is a text field with a button that opens a list of values.

```haskell
import qualified GUI.Widget.Combo as Combo

combo <- Combo.new (T.pack "")
Combo.setPlaceholder combo (T.pack "city")
Combo.setItems combo [T.pack "Moscow", T.pack "Kazan"]
Combo.onSelected combo $ \city -> Label.setText label city
```

The line can be typed. Down or a click on the button at the right opens the list, at most eight rows; the rest scroll with the wheel and the arrows. Enter and a click on a row write it into the field and run `onSelected`. `onChanged` runs both for typing and for a choice. Escape and a click outside the list close it without changing the text; that click does not reach the widget under the list. Clicking the button again closes the list too.

## Text view

`GUI.Widget.TextView` is a multiline editor. The text wraps on words. A vertical scrollbar appears when the laid-out text is taller than the view.

```haskell
view <- TextView.new (T.pack "First line\nSecond line")
TextView.onChanged view $ \text -> pure ()
TextView.onCaret view $ \i -> pure ()
```

`getText` returns the document. An inserted image is one caret position and appears in that string as U+FFFC. `getSelection` is the text between the caret and the anchor. `setCaret` moves both the caret and the view so the caret stays visible. Indices are character positions in `getText`.

`setHighlights` paints background bands. `setColors` paints the glyphs themselves. Each item is a half-open range and a `Color`:

```haskell
TextView.setHighlights view [(0, 5, Color 255 240 180 255)]
TextView.setColors view [(6, 11, Color 180 40 40 255)]
```

A later range is drawn over an earlier one. Typing does not shift the ranges. `setText` clears highlights, colors, and the undo stack.

Keys: arrows, Home, End, Page Up, Page Down, and the wheel scroll the caret or the view. Tab inserts a tab stop, which is drawn as eight spaces and does not move focus. Ctrl+C copies the selection. A selection that is exactly one image is copied as an image. Ctrl+V pastes an image when the clipboard has one, and otherwise pastes text. Ctrl+Z undoes user edits, up to 100 steps.

## Notebook

`GUI.Widget.Notebook` shows one page under a row of tabs. The other pages stay in the widget tree, so their state is kept, but they are hidden and do not receive clicks or keys.

```haskell
nb <- Notebook.new
Notebook.setTabStyle nb Notebook.closableTabs
i <- Notebook.appendPage nb (T.pack "One") view
Notebook.onSwitch nb $ \n -> pure ()
```

`appendPage` returns the new index. The first page becomes current and does not emit `onSwitch`. `setCurrent` and `getCurrent` select a page. Switching moves focus to the first focusable widget on that page and then runs `onSwitch` with the new index. `setTabText` renames a tab. `removePage` drops a page and selects a neighbour.

`TabStyle` currently has one field, `tabClosable`. `plainTabs` is the default from `new`. `closableTabs` draws a close button on every tab. The button removes that page. `onClose` runs first and receives the page index; return `True` to keep the page:

```haskell
Notebook.onClose nb $ \i -> do
  -- True cancels the close.
  pure False
```

The handler should not call `removePage` itself. A `True` result is the cancel.

## Tree

`GUI.Widget.Tree` shows a hierarchy of rows: files, objects, or any other tree. A branch has a disclosure mark. A vertical scrollbar appears when the open rows do not fit.

```haskell
tree <- Tree.new
Tree.setItems tree
  [ Tree.TreeItem (T.pack "Project")
      [ Tree.TreeItem (T.pack "src") [Tree.TreeItem (T.pack "Main.hs") []]
      , Tree.TreeItem (T.pack "README") []
      ]
  ]
```

`TreeItem` is a label and its children. An empty child list is a leaf. `setItems` replaces the whole tree, starts every node collapsed, and invalidates every `Node` obtained earlier.

`insert` appends one row. `Nothing` as the parent means a new root. The `Bool` is `True` when the row should show a disclosure mark before it has children, which is how a folder is filled later:

```haskell
folder <- Tree.insert tree Nothing (T.pack "src") True
_ <- Tree.insert tree (Just folder) (T.pack "Main.hs") False
Tree.setExpanded tree folder True
```

`getRoots`, `getChildren`, and `getParent` walk the hierarchy. `select` and `getSelected` are the current row. `onSelect` runs with `Just` the new row, or `Nothing` when the selection is cleared. `onExpand` runs after a branch opens or closes; the `Bool` is the new state. `onActivate` runs for Return, and for a second click on the same leaf within half a second.

Keyboard, when the tree is focused: Up and Down move the selection, Left collapses a branch or jumps to its parent, Right expands a branch or enters its first child, Home and End go to the ends, Page Up and Page Down move by a page, Space toggles a branch. Return toggles a branch and then runs `onActivate`. The wheel and the scrollbar move the view without changing the selection.

A `Node` stays valid until that row is removed or `setItems` replaces the tree. Operations on a stale `Node` do nothing, except `insert` under an unknown parent, which fails.

## Form

`GUI.Form` is a separate window. Every open form is served by the one `run` loop; there is no nested loop. Each form has its own choice handler.

```haskell
import qualified GUI.Form as Form

form <- Form.new (T.pack "City")
Form.setChild form box
Form.setResult form (Entry.getText entry)
Form.onAccept form $ \city ->
  Table.setCell table row 1 city
Form.present form False
```

`setResult` is read when the user confirms. `onAccept` sets the handler: it receives that text and runs before the window closes. Another `onAccept` adds a handler for this form only. `Form.accept` runs them. `Form.cancel` and closing the window do not. `present` shows the window and returns immediately; calling it again while the window is open does nothing.

The second argument of `present` is the modality. `False` leaves the other windows alone. `True` opens the form modally over the window that is active now: that window ignores mouse clicks, and if it is activated it gives focus to the open form. After the form closes, the parent takes input again.

`Form.setMenu` places a menu at the top of the form. An empty menu removes the bar. `GUI.Menu` builds the entries: `item` is a command with a handler, `submenu` opens a nested list, and `separator` draws a line.

```haskell
import qualified GUI.Menu as Menu

Form.setMenu form $ Menu.menu
  [ Menu.submenu (T.pack "File")
      [ Menu.item (T.pack "Close") (Form.cancel form)
      ]
  ]
```

A click on a submenu opens its list. A click on a command runs the handler and closes the menu. Clicking the open title again, clicking outside the list, and Escape close it; that click does not reach the form's contents. While the list is open, the arrows move the highlight, Right enters a nested list, and Enter runs the command.

`Menu.context` shows the same menu on a right-click. `Form.setContext` does that for the whole form. A right-click on a widget with no menu of its own walks up to the parent. An empty menu removes the handler. The list opens at the click. A command runs on click and closes the list. A left-click outside the list, and Escape, close it without delivering that click to the contents. A right-click outside closes it and opens the menu of the widget under the pointer, when that widget has one.

## Table

`GUI.Widget.Table` shows rows and columns. A cell is a text field and is always visible. When `columnEditable` is `True`, a click opens the editor: Enter stores the value, Escape discards it, and Tab stores it and moves to the next editable field.

`columnChoose` adds a "..." button to every cell of that column. The function receives the row and opens a form. That is where the program names the form and, through `onAccept`, which handler runs when a value is chosen:

```haskell
Table.setColumns table
  [ Table.Column (T.pack "Name") True Nothing
  , Table.Column (T.pack "City") True (Just openCity)
  ]

openCity row = do
  form <- Form.new (T.pack "City")
  Form.onAccept form $ \city -> Table.setCell table row 1 city
  Form.present form True
Table.setRows table
  [ [T.pack "Anna", T.pack "Moscow"]
  , [T.pack "Boris", T.pack ""]
  ]
```

A short row is padded with empty text, and extra cells are dropped. `setCell` and `getCell` address one field. An index past the end leaves the table unchanged, and `getCell` returns empty text. `appendRow` adds a row and returns its index. `setChooser` replaces the choice function of one column; `Nothing` removes the button.

`onEdited` runs after a committed edit when the stored text changed. The arguments are the row, the column, and the new text. A choice in a form does not come here: the form's `onAccept` handler receives it. `setCell` does not run `onEdited`.

When the table is focused, the arrows move the selected cell, Home and End move along the row, and Page Up and Page Down move by a page. Enter starts editing, or opens the form when the column is choice-only. Space presses the choice button. The wheel and the scrollbar move the rows.

## File dialogs

`GUI.Dialog` opens the platform file dialog. Call it on the UI thread, from a click handler or another widget callback.

```haskell
import GUI.Dialog

chosen <- openFile FileDialog
  { dialogTitle = T.pack "Open"
  , dialogFilters =
      [ FileFilter (T.pack "Text") (T.pack "*.txt")
      , FileFilter (T.pack "All") (T.pack "*.*")
      ]
  , dialogDirectory = ""
  , dialogName = ""
  }
```

`openFile` and `saveFile` return `Nothing` when the user cancels. `saveFile` uses `dialogName` as the suggested file name. An empty filter list becomes a single "all files" filter.

## Fonts and images

`run` loads the first TrueType font it can find (Segoe UI, Arial, or Tahoma on Windows; DejaVu, Liberation, or another face on Linux) and makes it current. Kerning comes from GPOS, and from the `kern` table when GPOS has no pair. A character missing from that face is drawn from the next font file found, up to eight fallback faces. Glyph 0, the box with a question mark, counts as missing and is not drawn. Bold and italic try the regular face of the same family first. A `.ttc` collection uses its first face. `GUI.Text.Font.setCurrentFont` replaces the face for later drawing. `loadFontFile` reads one `.ttf` or `.ttc` file. Files of the same family in that directory supply bold, italic, and bold italic. Hinting is not applied. CFF (PostScript) outlines are not read.

```haskell
font <- loadFontFile "C:\\Windows\\Fonts\\segoeui.ttf"
setCurrentFont font
```

`useWidestFallbacks` replaces the fallback list of the current face. It keeps the seven files with the most characters, and adds the face with the most emoji when that face is not already among those seven. The list holds at most eight files. It runs from the smaller character map to the larger one, so the last file is the most complete. The editor demo calls it before creating the text views. A character map counts only characters that map to a glyph other than glyph 0.

`GUI.Image` decodes an 8-bit RGB or RGBA PNG that is not interlaced, and encodes a tightly packed top-down BGRA buffer:

```haskell
case decodePng bytes of
  Just (w, h, bgra) -> encodePng w h bgra
  Nothing -> B.empty
```

`logicalImage scale width height pixels` keeps one sample from each `scale` by `scale` block. Scale `1` returns the same buffer. The `Color` used by widgets is red, green, blue, alpha, each a `Word8`: `Color 46 52 54 255`.

## Style

`setStyle` from `GUI.Widget` replaces the chrome of one widget: margin, padding, border, colors, font size, font variant, and whether text wraps. Copy a preset and change the fields you need:

```haskell
import GUI.Style
import GUI.Types (Color (..), Edges (..), FontVariant (..))

setStyle label $
  labelStyle
    { styleFontSize = 20
    , styleVariant = Bold
    , styleFg = Color 20 20 20 255
    , stylePadding = Edges 4 8 4 8
    }
```

`styleVariant` is `Regular`, `Bold`, `Italic`, or `BoldItalic`. When that file is not next to the loaded font, drawing uses the loaded face.

`Edges` is top, right, bottom, left. `edges n` sets all four sides. Presets live in `GUI.Style`: `defaultStyle`, `windowStyle`, `labelStyle`, `buttonStyle`, `entryStyle`, `textViewStyle`, `headerStyle`. `textViewStyle` is `entryStyle` with word wrap. `accentColor` is the focus color. The font size is in pixels, and the backend scales it with the display.

`buttonStyle` follows the default AntdUI button: a white face, a `#D9D9D9` border, dark text, and `styleRadius` 6. Hover turns the border and the text `#4096FF`; pressing turns them `#0958D9`. Window-caption buttons stay rectangular.

Padding and border are included in the widget's size request and inset the content. The window's own padding is the gap around its child.

## A custom widget

Ordinary programs do not need this. `GUI.Widget.newWidget` takes an operations record and a `Style`:

- `opMeasure` reports the minimum and natural size on one axis.
- `opPlace` receives the allocated rectangle and places children.
- `opSnapshot` returns a `RenderNode`: fills, strokes, text, images, clips, and groups.
- `opEvent` handles a pointer, key, or scroll event and returns `True` when the event is consumed.
- `opPrePress` may claim a press before the normal hit test, which is how a window starts a resize.

`noopOps` is a widget that draws its background and border and does nothing else. `queueDraw` schedules a repaint of the top-level window.

## Modules

Import the widget modules qualified. `GUI` exports only `run`, `quit`, and `post`.

| Module | Role |
| --- | --- |
| `GUI` | Event loop and `post` |
| `GUI.Widget` | Shared widget operations, expand, align, style, focus |
| `GUI.Widget.Window` | Top-level window |
| `GUI.Widget.Box` | Row or column |
| `GUI.Widget.Grid` | Columns and rows |
| `GUI.Widget.Label` | Non-editable text |
| `GUI.Widget.Button` | Clickable button |
| `GUI.Widget.Entry` | One line of text |
| `GUI.Widget.Combo` | Text field with a value list |
| `GUI.Widget.TextView` | Multiline text, images, highlights |
| `GUI.Widget.Notebook` | Tabs |
| `GUI.Widget.Tree` | Hierarchy |
| `GUI.Widget.Table` | Table: view, edit, choice button |
| `GUI.Form` | Window with a choice handler |
| `GUI.Menu` | Form menu and the right-click popup |
| `GUI.Dialog` | Open and save dialogs |
| `GUI.Style`, `GUI.Types` | Colors, edges, alignment, presets |
| `GUI.Text.Font` | Current TrueType face |
| `GUI.Image` | PNG decode and encode |

`GUI.Backend.Wayland.Wire`, `GUI.Backend.Wayland.Xkb`, `GUI.Backend.DBus`, and `GUI.Text.Ttf` are the protocol and font parser used by the backends. A program that only builds windows does not import them.
