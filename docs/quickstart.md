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

Add `ltest` to the test profile dependencies. The published `ltest` `0.14.0`
supports the default runner:

```bash
# Run the default unit group
rebar3 as test lfe ltest

# Verbose output
rebar3 as test lfe ltest --verbose
```

The current unreleased provider and library source candidates add module and
group selection:

```bash
# Select a test module
rebar3 as test lfe ltest --module calculator-tests

# Select multiple modules in the system group
rebar3 as test lfe ltest --test-type system --module database-tests,api-tests

# Run all groups for selected modules
rebar3 as test lfe ltest --test-type all --module calculator-tests,support-tests
```

`--suite` / `-s` is an alias for `--module` / `-m`; if both are supplied, they
must identify the same set. Repeating a module, suite, or test-type option uses
its last value. Without `--test-type`, ltest selects its default `unit` group.
`--test` / `-t` does not select functions: with the selector-capable library,
ltest returns an unsupported-selector error before tests run. Use
`--test-type` to choose a group.

Published `rebar3_lfe` `0.5.8` has legacy `--suite` support but no
`--module` / `-m` or `--test-type` / `-T`. Its `--suite` value can select a
module when paired with the current selector-capable library. Published
`ltest` `0.14.0` does not implement the selector contract. With the current
provider, supplying a module, suite, or function selector with a library that
lacks the documented selector support returns an error before EUnit. Calls
without selectors and calls with only a test type retain existing library
behavior. The full
new command-line contract requires both current unreleased source candidates.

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
    {i, "include"},  % Additional include dir
    {outdir, "ebin"} % Output directory
]}.
```

### First Files

Compile certain files before others:

```erlang
{lfe_first_files, [
    "src/records.lfe",
    "src/macros.lfe"
]}.
```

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

## Next Steps

- Read the [Command Reference](commands.md)
- Learn about [Packages](packages.md)
- Check out [Examples](../examples/)
- See [Configuration](configuration.md) for advanced options
