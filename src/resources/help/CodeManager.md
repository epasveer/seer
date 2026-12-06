## Code Manager

### Introduction
This is the main part of Seer that shows source files as they are opened. Opening a source file can happen in three ways:

* The program reaching a stopping point (via a 'step', 'next', or breakpoint).
* Clicking on a frame in the Stack Info browser.
* Clicking on a filename in the Source browser (Source/Symbol/Library browser).

As well as the source files, Seer can show the code's assembly as a tab. See:
```
    View->Assembly
```
Or
```
    Config->Assembly
```

When in a source file, using the RMB will bring up a menu to do any of these:

* Create a breakpoint
* Create a printpoint
* Enable/disable a breakpoint or printpoint
* Execute the program to a certain line in the source file.

A single click on a variable selects (highlights) it. A longer expression can be selected by dragging
the mouse over it. Neither one adds anything to the Variable Logger. Once selected, the variable or
expression can be added to one of these via the RMB:

* Variable Logger
* Variable Tracked
* Memory Visualizer
* Array 2D Visualizer
* Struct Visualizer

### Keys

The easiest method for logging a variable to the Variable Logger is to double-click the variable text in the source. Only a double-click logs the variable. A single click or a drag only selects it. When doing this, a key modifier (shift and/or ctrl) can be used to prepend a '*' and/or '&' to the variable. This will better handle pointers and references.
```
      Double-Click
      Modifier      Description                           Example
      ------------  ------------------------------------  -----------------------
      None          No modifier is prepended to variable  'argc'
      Shift Key     Prepend '&' to variable               '&argc'
      Ctrl Key      Prepend '*' to variable               '*argc'
      Ctrl+Shift    Prepend '*&' to variable              '*&argc'
```

Other key sequences.
```
      Keys          Description
      ------------  ------------------------------------
      Alt+LMB       Goto function definition identified by
                    text under cursor.
      F12           Goto function definition identified by
                    text at the text cursor.
      ESC           Clear any selected text.
      ^F            Bring up a text search bar in the
                    source window.
      ^L            Bring up a line number search bar in
                    the source window.
      ^O            Bring up a file bar to help locate the file
                    for the source (in case it isn't in the
                    directory that GDB thinks it is).
```

### Buttons

There are these buttons:

* File open.  Open a file. Can be any file, as long as it is plain text.
* Close files. Bring up a dialog to easily select source files to close.
* Search. Open the search bar.
