Self-checking regression test for tracepoint insert errors.

Builds the real Seer widgets and feeds fake gdb MI replies through the
signal path. Checks that:

  - a tracepoint with an unknown symbol shows gdb's error once
  - a tracepoint with bad syntax shows gdb's error once
  - state errors like "No registers." are still filtered
  - errors from setting the disassembly flavor at launch are filtered
  - a bad breakpoint condition shows its error and escapes quotes
  - bad breakpoint/printpoint inserts show their errors once
  - a non-filtered tracepoint insert error is shown once, not twice
  - a successful tracepoint insert adds no error
  - each new tracepoint gives a warning if the target doesn't support tracing

Exits 0 when all checks pass.

Build and run (Linux / macOS; needs Qt6 dev packages and pkg-config):

    make -j
    ./hellotracepointerror
