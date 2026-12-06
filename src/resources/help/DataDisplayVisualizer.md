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
* Layout
* Displays
* Refresh and Auto mode
* Print
* The display area

### Expression entry field

Enter an expression and hit return. A new display is created below the existing ones.

If the expression is already displayed, that display is selected instead.

### Undisplay

The '-' button removes the selected displays. The Delete key does the same.

The trashcan button removes all displays, selected or not.

Displays that depend on a removed display are kept.

### Layout

Arranges the displays left to right. Displays that nothing points to are placed side by side along the top.
A display's dependents are placed to its right, stacked downward in the order of the pointers that created
them. The next independent display starts past the whole tree. When a tree would go past the right edge of
the window, it wraps to a new row.

New displays are still added below the existing ones. Press Layout to rearrange them.

### Displays

Opens a list of all the displays, like DDD's "Displays" dialog. One line per display:

* Num — the number in the display's title.
* Expression — the displayed expression.
* State — enabled, disabled, or out of scope (hidden in the graph until it's back in scope).
* Scope — the function whose local variables the expression uses. Blank for an expression of globals only.
* Address — the address of the displayed data, if it has one.

Select one line, or several with Shift/Ctrl-click, then:

* Display... — asks for a new expression to display.
* Locals / Args — the same as "Display local variables" and "Display arguments" in the context menu. The
  button stays down while the display is shown. Press it again to remove the display.
* Enable / Disable — enables or disables the selected displays.
* Undisplay — removes the selected displays.

The selection follows the graph's selection, and the other way round. Out of scope displays can be selected in
the list, even though they're hidden in the graph. The list updates as the displays change.

### Refresh and Auto mode

Refresh re-evaluates all displays. Values that changed since the last refresh are highlighted.

In Auto mode, the displays are refreshed each time Seer reaches a stopping point (when you 'step' or 'next' or
reach a 'breakpoint').

### Print

Prints the whole graph, not just the part that's visible in the window. Choose "Print to File" in the print
dialog to save it as a PDF.

The graph prints at about its size on the screen, and is shrunk to fit if it's bigger than the page. It always
prints in the light colors, without the grid dots or the selection highlight.

### The display area

* Click a display to select it. Shift/Ctrl-click to select more. Drag on the background to select a group.
* Drag a display to move it. Arrows follow. Like DDD, an arrow is a straight line between the two displays, so
  it can leave and arrive on any side. It starts at the height of its pointer row.
* Double-click a pointer to display what it points to (`*pointer`). If that data is already displayed (same
  expression, or same address and type), an arrow is drawn to the existing display instead. Pointers back into the same
  display are drawn as a loop.
* Arrows to an existing display follow the pointer. After each refresh, if the pointer holds a different
  address, its arrow moves to the display of that type at that address. If nothing at that address is displayed, or the
  pointer is now null, the arrow is removed. A `*pointer` display keeps its arrow and shows whatever the
  pointer points to now.
* Double-click a struct or array row, or click its triangle, to hide or show its details.
* Ctrl + mouse wheel zooms.
* Hovering a row shows its full value. Long values are shortened in the display.

### Context menu

Using the RMB on a display:

* Display \*pointer — same as double-clicking a pointer.
* Display member — creates a new, independent display of that member.
* Show details / Hide details — for a struct or array row.
* Show all details / Hide all details — for the whole display.
* Disable / Enable — a disabled display shows just "(disabled)" and isn't refreshed, which saves time on a big
  display you don't need for now. Its arrows stay. Enabling it shows its contents again and refreshes it.
  Values that changed while it was disabled are highlighted. Works on the selected displays. Entering a
  disabled display's expression again also enables it.
* Undisplay — removes the display (or the selected displays).

Using the RMB on the background:

* Refresh displays
* Layout graph
* Print graph
* Edit displays... — same as the Displays button.
* Display local variables — like DDD, shows one display, "Locals", with all the local variables of the
  selected frame, like the Locals tab in the Stack Info view. Choose it again to remove it.
* Display arguments — the same for the function's arguments, "Args", like the Arguments tab.
* Select all
* Undisplay all
* Zoom in / Zoom out / Reset zoom

### Notes

* When the program exits, all displays are removed, like the rest of Seer clears its views. The window stays
  open.
* Like DDD, each display has a scope. An expression that uses a function's local variables or arguments
  belongs to that function. When you're stopped in another function, the display is hidden, even if that
  function has a variable of the same name, and it's shown again when you're back. Entering the same
  expression in the other function makes a new display, with that function as its scope. An expression of
  globals only has no scope, and is shown everywhere. Recursive calls of a function share its scope.

* When a display's variable goes out of scope (gdb says "No symbol ... in current context"), the display and
  its arrows are hidden, as in DDD. It's still refreshed at each stop, and shown again, in the same place,
  when the variable is back in scope. Values that differ from before it was hidden are highlighted. Other errors, like a pointer to memory that can't be read, show gdb's
  error message in the display until the expression is valid again. A new display that was never valid also
  shows the error, so a mistyped name isn't silently dropped. Entering a hidden display's expression again
  shows it, with the error. Undisplay all removes hidden displays too.
* The Locals and Args displays follow the program. After each stop they list the variables of the function
  you're stopped in, so they're never out of scope. Double-click a pointer in them to display what it points to,
  the same as in any display. They aren't expressions, so entering "Locals" makes a display of a variable
  named Locals.
* Runs of identical array elements are shown as one row, like `[3..12] = 0 <10x>`.
* Dependent displays keep their expression (like `*list->next`). After a refresh they show whatever that
  expression points to now.
* Displays are matched by address and type. A struct and its first member have the same address, but different
  types, so an arrow goes to the right one. Types are compared by name, so a typedef and the struct it names
  don't match, and a new display is made instead.
