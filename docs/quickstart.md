# Quick Start Guide

Get up and running with r3lfe in 5 minutes.

## Installation

### New Project

```bash
# Create project directory
mkdir my-lfe-app
cd my-lfe-app

# Create rebar.config
cat > rebar.config <<EOF
{plugins, [
    {rebar3_lfe, "~> 0.5"}
]}.

{deps, [
    {lfe, "~> 2.0"}
]}.
EOF

# Create source directory
mkdir src

# Create a simple module
cat > src/myapp.lfe <<EOF
(defmodule myapp
 (export
  (hello 1)))

(defun hello (name)
  (io:format "Hello, ~s!~n" (list name)))
EOF

# Compile
rebar3 lfe compile

# Start REPL
rebar3 lfe repl
```

In the REPL:
```lfe
> (myapp:hello "World")
Hello, World!
ok
```

### Existing Project

Add to your `rebar.config`:

```erlang
{plugins, [
    {rebar3_lfe, "~> 0.5"}
]}.
```

Then:
```bash
rebar3 lfe compile
```

## Project Structure

### Simple Library

```
my-lib/
├── rebar.config
├── src/
│   ├── mylib.lfe
│   └── mylib-utils.lfe
└── test/
    └── mylib-tests.lfe
```

### With Packages (Nested Modules)

```
my-app/
├── rebar.config
├── src/
│   ├── myapp.lfe           → myapp
│   └── myapp/
│       ├── core.lfe        → myapp.core
│       └── utils/
│           └── helpers.lfe → myapp.utils.helpers
└── include/
    └── records.lfe
```

### Umbrella Project

```
my-umbrella/
├── rebar.config
└── apps/
    ├── web/
    │   ├── rebar.config
    │   └── src/
    │       └── web.lfe
    └── db/
        ├── rebar.config
        └── src/
            └── db.lfe
```

## Common Tasks

### Compiling

```bash
# Compile all files
rebar3 lfe compile

# Compile specific profile
rebar3 as prod lfe compile

# Verbose output
rebar3 lfe compile --verbose
```

### Cleaning

```bash
# Remove beam files
rebar3 lfe clean

# Remove everything (including deps)
rebar3 clean
```

### REPL

```bash
# Start REPL with project loaded
rebar3 lfe repl

# Start with specific apps
rebar3 lfe repl --apps myapp,mylib

# Run script before REPL
rebar3 lfe repl --script init.lfe
```

### Quick Expression Evaluation

```bash
# Evaluate expressions without starting a REPL
rebar3 lfe eval '(+ 1 2 3)'

# Complex expressions
rebar3 lfe eval '(lists:map (lambda (x) (* x x)) (list 1 2 3))'

# Call your project code
rebar3 lfe eval '(myapp:version)'
```

### Testing

```bash
# Run tests (requires ltest dependency)
rebar3 lfe ltest

# Run specific suite
rebar3 lfe ltest --suite my-suite

# Verbose output
rebar3 lfe ltest --verbose
```

### Releases

```bash
# Build release
rebar3 lfe release

# Build tar
rebar3 as prod lfe release tar
```

## Configuration

### Compiler Options

```erlang
{lfe_opts, [
    debug_info,      % Include debug info
    verbose,         % Verbose compilation
    {i, "include"}   % Additional include dir
]}.
```

rebar3 evaluates configuration files, profiles, configuration scripts and
overrides before the LFE compiler reads its options. The compiler uses those
effective values for the current application, including dependencies with
their own configuration. Its option precedence is built-in defaults, then
`lfe_opts`, then `erl_opts`; profile and override precedence follows rebar3's
normal rules.

Repeated `{i, "path"}` options keep their configured order, and distinct
`{d, NAME}` definitions are retained. A later definition with the same macro
name replaces the earlier one. Relative include paths are resolved from the
application directory. `lfe_include_dirs` entries are searched in their
configured order after LFE's current source directory and default roots. The
plugin uses rebar3's effective application `ebin` directory for compiled
beams; set profile-specific output through the native rebar3 configuration
rather than an `lfe_opts` `outdir` example.

Changing an effective compiler option, such as switching between
`debug_info` and `no_debug_info`, rebuilds the affected LFE sources on the
next compile command even when their source files have not changed. A later
compile with the same options and inputs skips those sources. Existing build
metadata without the current option record causes one rebuild, after which
normal no-op behavior resumes. Header and source freshness still relies on
the recorded file timestamps; rewriting a file while preserving its path and
timestamp is outside that check.

### First Files

Compile certain files before others:

```erlang
{lfe_first_files, [
    "src/records.lfe",
    "src/macros.lfe"
]}.
```

The listed files compile in this order before the remaining changed sources.
Entries may name a source by its exact path relative to the application
directory or by its dotted logical filename relative to a configured source
directory (for example, `macro.priority.lfe` for `src/macro/priority.lfe`).
Entries are validated against the original sources in the application's main
and native extra source directories. This lets a native extra-source compile
recognize a configured file from another source root without adding that file
to the current compile batch or output directory. Missing entries and logical
names that identify more than one source are reported before any LFE source
worker runs.

### Source Directories

```erlang
{src_dirs, [
    "src",
    "extra_src"
]}.
```

### Include Directories

```erlang
{lfe_include_dirs, [
    "include",
    "extra_include"
]}.
```

### Header dependencies and incremental builds

The scanner follows literal `include-file` and `include-lib` forms in
executable top-level forms and `progn`. Module attributes are data, and
ordinary function or macro bodies are not traversed. It follows transitive LFE
includes and the active Erlang header (`.hrl`) files selected by the native
preprocessor.

Generated include names, compile-time evaluation, unknown top-level macros,
malformed input, and unresolved includes are treated conservatively: the file
is compiled on each invocation, and normal compiler errors are preserved.
Successful literal closures are incrementally fresh when the recorded input
paths and filesystem modification times are unchanged and every beam emitted
by the compiler still exists. This timestamp-based check does not detect a
content change that preserves the same path and modification time.

## Next Steps

- Read the [Command Reference](commands.md)
- Learn about [Packages](packages.md)
- Check out [Examples](../examples/)
- See [Configuration](configuration.md) for advanced options
