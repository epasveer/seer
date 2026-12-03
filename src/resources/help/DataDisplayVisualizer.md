## DataDisplay Visualizer

### Introduction

The DataDisplay Visualizer shows data the way the GNU Data Display Debugger (DDD) does in its "Data Window".

Each expression is shown as a *display*: a box with a title (the display number and the expression) and the
expression's value. Structs, classes, and arrays are shown as a tree of `name = value` rows.

Pointers are shown as links. Double-clicking a pointer creates a new display of what it points to, connected
to the pointer by an arrow. This makes it easy to follow linked lists, trees, and other data structures, and
to watch the pointers change as you step through your program.

There's one DataDisplay window, like DDD's single "Data Window". Using "Add variable to a DataDisplay
Visualizer" from a RMB menu (in the source editor, the stack locals and arguments, the variable logger and
tracker, or the Struct visualizers) adds a display to that window, and brings it to the front. A new window is
opened only if none is open.

### Operation

The DataDisplay Visualizer has these main components

* Expression entry field
* Undisplay
* Refresh and Auto mode
* Layout
* Print
* The display area

### Expression entry field

Enter an expression and hit return. A new display is created below the existing ones.

If the expression is already displayed, that display is selected instead.

### Undisplay

The '-' button removes the selected displays. The Delete key does the same.

The trashcan button removes all displays, selected or not.

Displays that depend on a removed display are kept.

### Refresh and Auto mode

Refresh re-evaluates all displays. Values that changed since the last refresh are highlighted.

In Auto mode, the displays are refreshed each time Seer reaches a stopping point (when you 'step' or 'next' or
reach a 'breakpoint').

### Layout

Arranges the displays left to right. Displays that nothing points to are placed side by side along the top.
A display's dependents are placed to its right, stacked downward in the order of the pointers that created
them. The next independent display starts past the whole tree. When a tree would go past the right edge of
the window, it wraps to a new row.

New displays are still added below the existing ones. Press Layout to rearrange them.

### Print

Prints the whole graph, not just the part that's visible in the window. Choose "Print to File" in the print
dialog to save it as a PDF.

The graph prints at about its size on the screen, and is shrunk to fit if it's bigger than the page. It always
prints in the light colors, without the grid dots or the selection highlight.

### The display area

* Click a display to select it. Shift/Ctrl-click to select more. Drag on the background to select a group.
* Drag a display to move it. Arrows follow.
* Double-click a pointer to display what it points to (`*pointer`). If that data is already displayed (same
  expression, or same address), an arrow is drawn to the existing display instead. Pointers back into the same
  display are drawn as a loop.
* Double-click a struct or array row, or click its triangle, to hide or show its details.
* Ctrl + mouse wheel zooms.
* Hovering a row shows its full value. Long values are shortened in the display.

### Context menu

Using the RMB on a display:

* Display \*pointer — same as double-clicking a pointer.
* Display member — creates a new, independent display of that member.
* Show details / Hide details — for a struct or array row.
* Show all details / Hide all details — for the whole display.
* Undisplay — removes the display (or the selected displays).

Using the RMB on the background:

* Refresh displays
* Layout graph
* Print graph
* Select all
* Undisplay all
* Zoom in / Zoom out / Reset zoom

### Notes

* A display whose expression can't be evaluated (for example, a local variable that's out of scope) shows gdb's
  error message. It comes back when the expression is valid again.
* Runs of identical array elements are shown as one row, like `[3..12] = 0 <10x>`.
* Dependent displays keep their expression (like `*list->next`). After a refresh they show whatever that
  expression points to now.
