Self-checking regression test for Seer::parse, the function that takes
the frames, variables, and breakpoints out of gdb's MI records.

The records have the form gdb sends them in. Their values have brackets,
quotes, and backslashes, which must be read as plain text.

Build and run:

    make
    ./helloparse

Exits 0 when all checks pass.
