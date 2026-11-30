# Command Reference

Complete reference for all r3lfe commands.

## Core Commands

### compile

Compile LFE source files.

```bash
rebar3 lfe compile [OPTIONS]
```

**Features:**
- Incremental compilation (only changed files)
- Header dependency tracking
- Nested modules compile from original source paths; path-derived module identity collisions are rejected before compilation
- Parallel compilation
- Progress reporting

**Options:**
- `--verbose` - Detailed output

**Examples:**
```bash
# Basic compilation
rebar3 lfe compile

# Verbose output
rebar3 lfe compile --verbose

# Specific profile
rebar3 as prod lfe compile
```

### clean

Remove compiled files.

```bash
rebar3 lfe clean
```

**What it removes:**
- All `.beam` files in the application `ebin/` directory
- Cached dependency information

**Examples:**
```bash
# Clean current project
rebar3 lfe clean

# Clean all (including deps)
rebar3 clean
```

### format

Reformat LFE source files to LFE style conventions.

```bash
rebar3 lfe format [OPTIONS]
```

**What it does:**
Reformats every `.lfe` file in the project's source directories (default: `src/`)
to the LFE style conventions: 80-column width, 2-space indentation, the
`lfe-indent.el`-derived special-form table. The formatter is:

- **Comment-preserving** — all comments (leading, trailing, block) are kept in
  place
- **Idempotent** — formatting an already-formatted file is a no-op
- **Token-preserving** — no identifiers, literals, or punctuation are added,
  removed, or altered (export/import entry sorting is the one intentional
  reorder)
- **AST-equivalent** — the formatted output parses to the same Lisp structure
- **Zero new runtime dependencies**

**Behavior (knowledge-gated layout):**
Known LFE special forms (`defun`, `let`, `case`, `cond`, `if`, `try`, etc.) are
laid out canonically per the `lfe-indent.el` table; unknown or data-oriented
forms preserve the author's line breaks (reindented to the correct column).
`export` and `import` clauses are always rendered one-per-line at +1 under the
keyword, alphabetically sorted by name then arity — sort is suppressed when any
entry carries a developer comment.

**Options:**
- `--dry-run` — print formatted output to stdout; no files written
- `--check` — CI mode: exit non-zero if any file is not already formatted; no
  files written
- `--path P` — restrict to a single `.lfe` file or a directory (recursive)

`--dry-run` and `--check` are mutually exclusive.

**Examples:**
```bash
# Format every .lfe file in the project (in place)
rebar3 lfe format

# Restrict to one directory (recursive)
rebar3 lfe format --path src/sub

# Restrict to one file
rebar3 lfe format --path src/mymodule.lfe

# Print formatted output to stdout, write nothing
rebar3 lfe format --dry-run

# CI gate — exit non-zero if any file is unformatted
rebar3 lfe format --check
```

### repl

Start an LFE REPL.

```bash
rebar3 lfe repl [OPTIONS]
```

**Features:**
- Project and deps on code path
- Optional app startup
- Script execution
- Distributed node support

**Options:**
- `--name NAME` - Long node name
- `--sname NAME` - Short node name
- `--setcookie COOKIE` - Node cookie
- `--apps APPS` - Comma-separated apps to start
- `--script PATH` - Script to run before REPL

**Examples:**
```bash
# Basic REPL
rebar3 lfe repl

# With node name
rebar3 lfe repl --sname mynode

# Start specific apps
rebar3 lfe repl --apps myapp,mylib

# Run initialization script
rebar3 lfe repl --script init.lfe
```

**In REPL:**
```lfe
> (help)                    ; Show help
> (myapp:start)             ; Call your code
> (c "src/myapp.lfe")       ; Recompile file
> (q)                       ; Quit
```

### eval

Evaluate a single LFE expression from the command line.

```bash
rebar3 lfe eval '<expression>'
```

**Features:**
- Quick expression evaluation without starting a REPL
- Full LFE language support (lambdas, let, conditionals, etc.)
- Access to compiled project modules and dependencies
- Proper LFE-formatted output

**Use Cases:**
- Quick calculations and data transformations
- Testing function calls during development
- One-off data processing tasks
- CI/CD scripts and automation
- Debugging and exploration

**Examples:**
```bash
# Simple arithmetic
rebar3 lfe eval '(+ 1 2 3)'
# Output: 6

# Complex calculation
rebar3 lfe eval '(* 2 (+ 1 2 3 4 5 6))'
# Output: 42

# List operations
rebar3 lfe eval '(lists:map (lambda (x) (* x x)) (list 1 2 3 4 5))'
# Output: (1 4 9 16 25)

# Conditionals
rebar3 lfe eval '(if (> 5 3) 'yes 'no)'
# Output: yes

# Let bindings
rebar3 lfe eval '(let ((x 10) (y 20)) (+ x y))'
# Output: 30

# I/O operations
rebar3 lfe eval '(: io format "Hello from LFE!~n" ())'
# Output: Hello from LFE!
#         ok

# Call compiled project code
rebar3 lfe compile
rebar3 lfe eval '(myapp:version)'

# Use with pipes
echo "data" | rebar3 lfe eval '(: io get_line "")'
```

**Shell Quoting:**

The expression must be quoted to prevent shell interpretation:

```bash
# Good - single quotes
rebar3 lfe eval '(+ 1 2 3)'

# Good - escaped double quotes
rebar3 lfe eval "(+ 1 2 3)"

# Bad - unquoted (shell will interpret parentheses)
rebar3 lfe eval (+ 1 2 3)  # Error!
```

**Notes:**
- Expressions are evaluated in a clean LFE environment
- The compiled project and dependencies are available on the code path
- Side effects (I/O, file operations, etc.) are executed
- The result is printed in LFE format, not Erlang format
- Only a single expression is evaluated (use `progn` for multiple forms)

### ltest

Run tests using ltest framework.

```bash
rebar3 lfe ltest [OPTIONS]
```

**Requirements:**
- Add `{ltest, "~> 0.14"}` to the test profile dependencies. ltest remains an
  optional dependency owned by each consuming project.
- Published ltest 0.14.0 provides truthful pass/failure results for ordinary
  runs. Module selection is available only when the loaded ltest exports its
  selector capability; published 0.14.0 does not.

**Options:**
- `--module NAME` or `-m NAME` - Select one or more test modules (requires
  selector-capable ltest)
- `--suite NAME` or `-s NAME` - Alias for `--module`
- `--test-type TYPE` or `-T TYPE` - Select `unit`, `system`, `integration`, or
  `all`
- `--test NAME` or `-t NAME` - Function selection is unsupported and is
  rejected before tests run
- `--verbose` - Detailed output

Without `--test-type`, ltest runs the default `unit` group. A test type selects
the group of tests; `--module` narrows that group to named modules when the
loaded library supports selectors. The provider checks the API at runtime and
fails before running tests when a requested module selector is unsupported.
It never widens an unsupported selector into an all-tests run. A failing test
returns a nonzero command result when used by rebar3.

**Examples:**
```bash
# Run the default unit group
rebar3 as test lfe ltest

# Run all test groups
rebar3 as test lfe ltest --test-type all

# Select a module with a selector-capable ltest library
rebar3 as test lfe ltest --module calculator_tests

# The suite spelling is an alias for module selection
rebar3 as test lfe ltest --suite calculator_tests

# Verbose output
rebar3 as test lfe ltest --verbose
```

### release

Build an OTP release.

```bash
rebar3 lfe release [OPTIONS]
```

**Requirements:**
- relx configuration in `rebar.config`

**Examples:**
```bash
# Build release
rebar3 lfe release

# Production release
rebar3 as prod lfe release

# Create tar
rebar3 as prod lfe release tar
```

**Configuration:**
```erlang
{relx, [
    {release, {myapp, "0.1.0"}, [
        myapp,
        sasl
    ]},
    {dev_mode, false},
    {include_erts, true}
]}.
```

### versions

Display version information.

```bash
rebar3 lfe versions
```

**Shows:**
- Project applications and versions
- LFE version
- Erlang/OTP version
- rebar3 version
- r3lfe version

**Example output:**
```
=== Project Applications ===
  myapp                0.1.0

=== Languages ===
  lfe                  2.2.2
  erlang               27
  erts                 14.2.1

=== Build Tools ===
  rebar3               3.25.0
  r3lfe               0.5.8
```

## Script Commands

### run

Run an LFE project's main/1 function.

```bash
rebar3 lfe run [OPTIONS] [-- ARGS...]
```

**Use Cases:**
- Quick testing during development
- Running utility scripts
- Ad-hoc data processing
- Project maintenance tasks

**Options:**
- `--main FILE` or `-m FILE` - Path to LFE file with main/1
- `--script FILE` or `-s FILE` - Alias for --main (compatibility)

**Configuration:**
```erlang
%% In rebar.config
{lfe, [
    {main, "scripts/process.lfe"}
]}.
```

**Examples:**
```bash
# Run configured main
rebar3 lfe run

# Specify file
rebar3 lfe run --main scripts/analyze.lfe

# Pass arguments
rebar3 lfe run -- input.txt output.txt

# Full example
rebar3 lfe run -m scripts/calc.lfe -- 1 2 3 add
```

**Main Function Signature:**
```lfe
(defmodule myscript)

(defun main (args)
  "Args is a list of binaries: [<<\"arg1\">>, <<\"arg2\">>, ...]"
  (io:format "Received ~p arguments~n" (list (length args)))
  ;; Process args
  0)  ; Return exit code
```

## Escript Commands

### escriptize

Build a standalone executable escript.

```bash
rebar3 lfe escriptize
```

**Requirements in rebar.config:**
```erlang
{escript_main_app, myapp}.
{escript_name, "myapp"}.
{escript_emu_args, "%%! +sbtu +A1\n"}.
```

**Main module requirements:**
```lfe
(defmodule myapp
  (export (main 1)))

(defun main (args)
  ;; Your logic here
  0)
```

**Output:**
```
_build/default/bin/myapp  # Standalone executable
```

**Examples:**
```bash
# Build escript
rebar3 lfe escriptize

# Run directly
./_build/default/bin/myapp arg1 arg2

# Or via run-escript
rebar3 lfe run-escript -- arg1 arg2
```

### run-escript

Execute a built escript.

```bash
rebar3 lfe run-escript [-- ARGS...]
```

**Features:**
- Automatically finds built escript
- Streams merged stdout and stderr
- Reports a nonzero child exit as a command failure
- Does not forward rebar3's stdin to the escript

The default timeout is `infinity`, so a long-running escript is not stopped
unless a timeout is configured. To set an inactivity timeout in milliseconds
(reset whenever the child writes output), add this to `rebar.config`:

```erlang
{lfe, [{command_timeout, 30000}]}.
```

Use `{command_timeout, infinity}` to state the unbounded default explicitly.
On timeout, output failure, or caller disconnect, the runner terminates and
observes the owned process group. On normal completion it does not signal the
group, so a background process intentionally left running by the command is
preserved. The executable must already be executable; the command does not
change its file mode. Building the plugin builds the Hex-managed `erlexec`
native helper, which requires a C++ compiler and `make` on platforms supported
by that dependency. Runtime command execution requires `SHELL` to name a usable
POSIX-compatible command shell. Before starting a user command, the plugin
checks that this shell can run the fixed builtin needed for owned-process
cleanup. A missing, nonexistent, or non-shell executable such as
`/usr/bin/true` fails before the user command starts. The plugin does not set
`SHELL` or substitute another shell.

**Examples:**
```bash
# Run without arguments
rebar3 lfe run-escript

# With arguments
rebar3 lfe run-escript -- --verbose --output file.txt

# Full workflow
rebar3 lfe compile
rebar3 lfe escriptize
rebar3 lfe run-escript
```

## Release Commands

### run-release

Execute commands on a built LFE OTP release.

```bash
rebar3 lfe run-release COMMAND [ARGS...]
```

For an exact, noninteractive argument vector, place `--` immediately after
`run-release`. The command and every following value are passed as data; empty
strings, commas, and another `--` are preserved. For example, this passes an
empty argument followed by a literal comma:

```bash
rebar3 lfe run-release -- escript bin/probe.escript "" ","
```

The existing form without this separator remains available for release
management commands such as `start`, `status`, and `stop`.

**Common Commands:**
```bash
# Start/Stop
rebar3 lfe run-release start
rebar3 lfe run-release stop
rebar3 lfe run-release restart

# Status
rebar3 lfe run-release status
rebar3 lfe run-release ping

# Console Access
rebar3 lfe run-release console
rebar3 lfe run-release remote_console
rebar3 lfe run-release attach
```

**Advanced Commands:**
```bash
# Upgrades/Downgrades
rebar3 lfe run-release upgrade 1.2.0
rebar3 lfe run-release versions

# Code Evaluation
rebar3 lfe run-release eval "application:which_applications()."
```

For noninteractive commands, stdout and stderr are streamed together, the
child's nonzero status is reported as a command failure, and stdin is not
forwarded. Rebar3 or the generated relx launcher may normalize numeric status
at the outer CLI boundary, so the exact child status is not promised by every
layer. Their default
inactivity timeout is 30 seconds; output resets the timer. Configure another
positive number of milliseconds or `infinity` with the same `{lfe,
[{command_timeout, Value}]}` setting shown above. This is an inactivity timeout,
not a total runtime limit. On timeout, output failure, or caller disconnect,
the runner terminates and observes the owned process group, including foreground
work performed by the generated `relx_escript` launcher. On normal completion
it does not signal that group, so intentionally surviving background processes
are preserved. The timeout setting applies to noninteractive commands;
console, remote-console, attach, and foreground continue through the existing
interactive path.
The release script must already have its executable bit set; `run-release`
does not change its file mode.

**Typical Workflow:**
```bash
# Build and test locally
rebar3 lfe compile
rebar3 lfe release
rebar3 lfe run-release console

# Production deployment
rebar3 as prod lfe release
rebar3 lfe run-release start
rebar3 lfe run-release status
```

## Utility Commands

### confabulate

Convert Erlang data files to LFE data files.

```bash
rebar3 lfe confabulate --input FILE [OPTIONS]
```

**Purpose:**
- Configuration file conversion
- Test data generation
- Interoperability between Erlang and LFE
- Data migration tools

**Options:**
- `--input FILE` or `-i FILE` - Input Erlang file (required)
- `--output FILE` or `-o FILE` - Output LFE file (default: `<input>.lfe`)
- `--force` or `-f` - Overwrite existing output file

**Examples:**
```bash
# Basic conversion
rebar3 lfe confabulate --input data.erl

# Custom output
rebar3 lfe confabulate -i config.erl -o app.config.lfe

# Force overwrite
rebar3 lfe confabulate -i data.erl --force
```

**Input (Erlang):**
```erlang
%% data.erl
{user,"alice","alice@example.com",admin}.
{user,"bob","bob@example.com",user}.
```

**Output (LFE):**
```lfe
;; data.lfe
#(user "alice" "alice@example.com" admin)
#(user "bob" "bob@example.com" user)
```

Pair with `defabulate` for roundtrip conversions between formats.
Terms are preserved as data: a printed LFE tuple such as `#(user ...)` is
read as a tuple. Treat input as trusted: native LFE 2.2.2 reader expressions
may execute while reading. The converter adds no further evaluation or
macro-expansion pass; parsing follows native reader semantics. LFE files use the
native reader's Latin-1 byte interpretation; symbols that cannot
be represented in that encoding fail before an output is created or replaced.
Conversion replaces an existing regular output only after the complete result
has been prepared. Replacement creates a new file inode; ownership, ACLs,
xattrs, hard-link relationships and crash durability are not preserved.

### defabulate

Convert LFE data files to Erlang data files.

```bash
rebar3 lfe defabulate --input FILE [OPTIONS]
```

**Purpose:**
- Configuration file conversion
- Test data generation
- Interoperability between LFE and Erlang
- Data migration tools

**Options:**
- `--input FILE` or `-i FILE` - Input LFE file (required)
- `--output FILE` or `-o FILE` - Output Erlang file (default: `<input>.erl`)
- `--force` or `-f` - Overwrite existing output file
- `--unwrap-list` - Unwrap exactly one proper-list form for legacy envelopes

**Examples:**
```bash
# Basic conversion
rebar3 lfe defabulate --input data.lfe

# Custom output
rebar3 lfe defabulate -i config.lfe -o app.config

# Force overwrite
rebar3 lfe defabulate -i data.lfe --force
```

**Input (LFE):**
```lfe
;; data.lfe
#(user "alice" "alice@example.com" admin)
#(user "bob" "bob@example.com" user)
```

**Output (Erlang):**
```erlang
%% data.erl
{user,"alice","alice@example.com",admin}.
{user,"bob","bob@example.com",user}.
```

By default, each top-level LFE form becomes exactly one Erlang term, including
lists and tuples. The converter adds no evaluation or macro-expansion pass
beyond native reading. Parsing follows the LFE 2.2.2 reader semantics. Treat
input as trusted: native reader expressions may execute while reading. Values that cannot be
rendered back as an Erlang literal data term are rejected before output
allocation. To convert a legacy file
containing one list envelope such as `(#(user alice) #(user bob))`, opt in explicitly:

```bash
rebar3 lfe defabulate --input legacy.lfe --unwrap-list
```

The option accepts exactly one proper-list form. Empty lists produce an empty
output file; missing, multiple, non-list or improper-list forms are rejected.
Without this option, a single list remains one nested list term.

Both converters stage a complete result in an exclusive temporary file beside
the chosen destination. The old output remains intact until publication. They
reject input/output aliases, output symlinks and non-regular output paths even
with `--force`. Existing permission bits are retained; replacement creates a
new inode and does not preserve ownership, ACLs, xattrs or hard-link
relationships. No crash-durability guarantee is made.

## Global Installation

Install r3lfe globally for use across all projects:

```bash
# Add to ~/.config/rebar3/rebar.config
{plugins, [r3lfe]}.

# Use in any project
cd any-lfe-project
rebar3 lfe compile
```
