<p align="center">
  <img src="images/seergdb-logo.svg" alt="Seer logo" width="160">
</p>

<h1 align="center">Seer</h1>

<p align="center">
  <b>A gui frontend to gdb for Linux.</b><br>
  A simple, yet pleasing gui to gdb.
</p>

<p align="center">
  <a href="https://flathub.org/en/apps/io.github.epasveer.seer"><img src="https://img.shields.io/flathub/v/io.github.epasveer.seer?label=Flathub" alt="Flathub"></a>
  <a href="https://github.com/epasveer/seer/releases"><img src="https://img.shields.io/github/v/release/epasveer/seer" alt="Latest release"></a>
  <a href="LICENSE"><img src="https://img.shields.io/github/license/epasveer/seer" alt="License: GPL-3.0"></a>
</p>

![Seer main view](images/mainview.png)

## Contents

* [Highlights](#highlights)
* [Languages](#languages)
* [Installation](#installation)
* [Building from source](#building-from-source)
* [Starting Seer](#starting-seer)
* [The Seer GUI](#the-seer-gui)
* [Visualizers](#visualizers)
* [Contributing](#contributing)
* [Support](#support)
* [License](#license)

## Highlights

* **Every way gdb can debug** - run, start, attach to a running process, connect to a gdbserver (network or serial),
  load a core file, or replay an RR trace. Sessions can be saved as project files.
* **Breakpoints, watchpoints, catchpoints, tracepoints, and printpoints**, each with its own manager. Breakpoints
  can be saved and reloaded.
* **Reverse debugging** - record execution and step backwards.
* **Variables, registers, stack frames, and threads** at a glance, plus a Logger and a Tracker that follow
  values as you step.
* **Assembly view** - step by instruction and set breakpoints in the disassembly.
* **Visualizers** - memory, DDD-style data display, 2D and 3D array charts, matrices, structs, parallel stacks, and images.
* **Detachable tabs**, configurable keys, editor colors, and light/dark themes.
* **A gdb console** - type gdb or gdb/mi commands directly when you need to.

## Languages

Because Seer talks to gdb, it can debug any language gdb supports. The `tests/` directory has example programs for
C, C++, Rust, Go, Fortran, Ada, D, Zig, Nim, Odin, COBOL, Objective-C, and CUDA, as well as MPI, ROCm, and
embedded targets (STM32, Raspberry Pi, simavr).

The wiki has notes for [Ada](https://github.com/epasveer/seer/wiki/Seer-and-Ada),
[D](https://github.com/epasveer/seer/wiki/Seer-and-D),
[Nim](https://github.com/epasveer/seer/wiki/Seer-and-Nim),
[Rust](https://github.com/epasveer/seer/wiki/Seer-and-Rust), and
[Zig](https://github.com/epasveer/seer/wiki/Seer-and-Zig).

## Installation

Seer needs `gdb` with the "mi" interpreter. Check by running `gdb --interpreter=mi`.

### Flathub (recommended)

    $ flatpak install flathub io.github.epasveer.seer

Or see Seer on the [Flathub website](https://flathub.org/en/apps/io.github.epasveer.seer).

> [!NOTE]
> Flatpak builds run gdb on the host with `flatpak-spawn --host`. Set this in the `GDB Launcher` setting.
> See [this comment](https://github.com/epasveer/seer/issues/377#issuecomment-3620844808) for details.

### Distribution packages

    $ pamac install seer          # Manjaro
    $ zypper install seergdb      # openSUSE Tumbleweed

### Beta builds

Beta versions of Seer are built from the latest code. They may be less stable.

* **Flatpak** - download `seer.flatpak` from the [flatpak-latest release](https://github.com/epasveer/seer/releases/tag/flatpak-latest), then:

      $ flatpak install -y --bundle --user seer.flatpak

* **Snap** - download the `.snap` file from the [snap-latest release](https://github.com/epasveer/seer/releases/tag/snap-latest), then:

      $ snap install seergdb_<version>.snap --dangerous

## Building from source

Requirements:

* Linux
* A C++17 compiler
* CMake 3.10 or newer
* Qt6 development packages: Core, Gui, Widgets, PrintSupport, Charts, Svg, and OpenGL

Build and install:

    $ git clone https://github.com/epasveer/seer
    $ cd seer/src
    $ mkdir build
    $ cd build
    $ cmake ..
    $ make seergdb
    $ sudo make install

The [Building Seer - Qt6](https://github.com/epasveer/seer/wiki/Building-Seer---Qt6) wiki page lists the packages
to install for some distributions, and other cmake options.

> [!NOTE]
> Seer is Qt6 only. Version 2.3 was the last version that builds with Qt5
> ([instructions](https://github.com/epasveer/seer/wiki/Building-Seer---Qt5)).

## Starting Seer

Seer is meant to be started from the command line, with the program to debug and how to debug it.

    $ seergdb --start  myprog arg1 arg2     # Debug myprog. Break in main().
    $ seergdb --run    myprog arg1 arg2     # Debug myprog. Run it without breaking.
    $ seergdb --attach <pid>                # Attach to a running process.
    $ seergdb --connect <host:port> myprog  # Connect to a gdbserver.
    $ seergdb --core <corefile> myprog      # Debug a core file.
    $ seergdb --rr <trace-directory>        # Replay an RR trace.
    $ seergdb                               # Choose the program and method in the Debug dialog.

See [Starting Seer](https://github.com/epasveer/seer/wiki/Starting-Seer) on the wiki for all the options,
or run `seergdb -h`.

## The Seer GUI

The main window shows:

* **Files, functions, types, and libraries** used by the program. Double click to open the source.
* **Code Manager** - the source (and assembly) tabs. Right-click a line for breakpoints, printpoints, or
  run-to-line. Double click a variable to log its value.
* **Variables and registers** - the Logger, the Tracker, and the cpu registers.
* **Breakpoint managers, gdb commands, and logs** - below the Code Manager.
* **Stack frames and threads** - double click to change the scope.
* **Console** - the program's input and output.

The [GUI Overview](https://github.com/epasveer/seer/wiki/GUI-Overview) wiki page describes every view and
dialog in detail, including the Assembly view and the Settings dialog.

## Visualizers

Visualizers can be opened from the `Visualizers` menu or by right-clicking a variable in the Code Manager.

### Memory Visualizer

Show raw memory as hex, octal, binary, or decimal, with ASCII or EBCDIC text, or disassemble it.

Memory | Disassembly
--- | ---
![](images/memoryvisualizer.png) | ![](images/memoryvisualizer_asm.png)

### Data Display Visualizer

The same idea as the DDD debugger's data display. Variables are shown as boxes with their name and value.
Pointers can be followed, and each one is shown as a new box linked to the previous one.

![](images/datadisplayvisualizer.png)

### Array 2D Visualizer

Plot the contents of an array.

Normal | Spline | Scatter
--- | --- | ---
![](images/arrayvisualizer.png) | ![](images/arrayvisualizer_spline.png) | ![](images/arrayvisualizer_scatter.png)

Two arrays can be used as an X-Y plot. For example, this simple `points` array forms the X-Y outline of a shape.

```c
int main() {
    int points[] = {50,1,20,91,97,35,2,35,79,91,50,1};
    return 0;
}
```

X values | Y values | XY values
--- | --- | ---
![](images/arrayvisualizer_x.png) | ![](images/arrayvisualizer_y.png) | ![](images/arrayvisualizer_xy.png)

### Matrix Visualizer

Show memory as a table of rows and columns. Set the number of rows and columns, the element type
(int16 to int64, unsigned, float32, float64), an offset and stride, and whether the matrix is row-major
or column-major.

### Array 3D Visualizer

Show three arrays, X, Y, and Z, as a 3D chart. The arrays can be a grid (X has `nx` values, Y has `ny` values,
and Z has `nx * ny` values, z = f(x,y)) or scattered points (element `i` of each array makes one point).

* Chart styles: scatter, line, surface, wireframe, surface + wireframe, and heat map.
* Contour lines on the surface and/or the floor of the chart.
* Drop lines, wall projections, and a color scale.
* Rotate, pan, and zoom with the mouse.

The `tests/hello3dplot` program has example data for surfaces and contours.

![](images/array3dvisualizer.png)

### Struct Visualizer

Show the contents of a C/C++ struct or a C++ class. This example shows `*this` for the current C++ class.
Members that are basic types can be edited.

![](images/structvisualizer.png)

There is also a **Basic Struct Visualizer** that is more lightweight, but can't follow pointers and can't be edited.

### ParallelStacks Visualizer

View and manage threads in a graph view, similar to Visual Studio's Parallel Stacks.

![](images/parallelstacksvisualizer.png)

### Image Visualizer

Show raw memory as an image.

![](images/imagevisualizer.png)

## Contributing

Bug reports, feature requests, and pull requests are welcome. Please read [CONTRIBUTING.md](CONTRIBUTING.md)
and [STYLEGUIDE.md](STYLEGUIDE.md) first.

## Support

Report bugs or request features by creating an [issue](https://github.com/epasveer/seer/issues) on GitHub.
You can also email Ernie Pasveer at epasveer@att.net.

More documentation is on [Seer's wiki](https://github.com/epasveer/seer/wiki).

## License

Seer is licensed under the [GNU General Public License v3.0](LICENSE).

## Stargazers

It's a wonderful world.

![](images/stargazer-map.svg)
