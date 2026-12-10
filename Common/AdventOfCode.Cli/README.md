# AdventOfCode.Cli

A command-line interface for running Advent of Code solutions.

## Description

This CLI tool provides a convenient way to execute and test your Advent of Code puzzle solutions from the command line.

## Usage

Call `App.RunAsync` from a `<OutputType>Exe</OutputType>` type project.


```csharp
using AdventOfCode;
using AdventOfCode.Cli;

public static class Day01 
{
    public static void Run(byte[] input, Action<int, string> output)
    {
        output(1, "part 1 solution");
        output(2, "part 2 solution");
    }
}

// You can manually create an array of solutions like this or use
// AdventOfCode.Cli.SourceGenerator to automatically generate it
// for you.

var days = [
    new Solution(2018, 1, "Run", Day01.Run),
    new Solution(2018, 2, "Run", Day02.Run),
]

await App.RunAsync(days);
```

## Features

- Run solutions for specific days and years
- Automatically downloads input files and checks solution values
- Performance timing

## External solutions

Solutions can also run out of process. The harness still downloads inputs, checks answers, writes result files and
benchmarks; a runner in `Common/runners` runs and times the solution. Python and Zig are supported.

### Python

Add a file named `DayNN.py` (two digit day) to `<year>/python/`:

```python
# 2025/python/Day01.py
def run(input: bytes, output):
    lines = input.splitlines()
    output(1, part1(lines))
    output(2, part2(lines))
```

- Every top-level function whose name starts with `run` is a separate solution. Files without one are ignored.
- `input` is the raw puzzle input. Call `output(part, value)` once per part.
- `print` goes to stderr, and is only shown by `test` if the solution fails.
- Dependencies go in `pyproject.toml` (`uv add <package>`). Shared helpers go in `Common/python/`.

[uv](https://docs.astral.sh/uv/) must be installed. It creates `.venv`, and installs Python if needed, on first use.

### Zig

Requires Zig 0.17.1. Add a file named `dayNN.zig` (two digit day) to `<year>/zig/`:

```zig
// 2020/zig/day01.zig
const std = @import("std");
const aoc = @import("aoc");

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    output.write(1, part1);
    output.write(2, part2);
}
```

- Every `pub fn` whose name starts with `run` is a separate solution.
- `arena` is reset between calls. `output.write` takes an integer or a string, and copies it.
- Use `std.debug.print` for debugging. Writing to stdout breaks the runner's protocol.

**The harness does not build.** After editing, build from the repository root, then run:

```sh
zig build                          # every day; zig build 2020-day01 for one
dotnet run -- run 2020:1
```

Each day is its own binary in `zig-out/bin`. They are built with `fast` optimization; use `-Doptimize=debug` or
`-Doptimize=safe` for safety checks. A day which fails to compile keeps its previous binary, so check the output of
`zig build`.

### Naming

External solutions are named by language, such as `py_run` and `zig_run`, so the usual name filters apply:

```sh
dotnet run -- run 2025:1:py            # only Python, for one day
dotnet run -- test '2025:*:py'         # only Python, for a year
dotnet run -- test 2025:1 '~2025:1:py' # everything but Python
```

Name filters are unanchored regular expressions, so `run` also matches `py_run` and `zig_run`; use `^run` for .NET only.

### Timing

The runner times only the calls to the solution, so process startup, interpreter startup and imports (including any
module-level work) are excluded. As with .NET solutions, `-r N` does one discarded warmup run when `N > 1`, then
reports the mean of `N` runs.

`bench` warms up for at least 0.25s and 3 runs, then samples for at least 2s and 10 runs (at most 1000). Results are
written to `BenchmarkDotNet.Artifacts/results/AdventOfCode.External-report.json`. Memory is not measured.

### Options

Set these in the `NorthPole` configuration section, or as environment variables.

| Option | Default | Description |
| --- | --- | --- |
| `Languages:<folder>:Command` | `uv run ... aoc_runner.py`, or the day's binary in `zig-out/bin` | Command line which starts the runner |
| `ExternalRoot` | first parent directory containing `Common/runners` | Replaces `{root}` |
| `ExternalTimeout` | `00:10:00` | Limit for one solution process |

The solution's path, function and options are appended to `Command`. It is split on spaces, honouring double quotes, and
then `{root}`, `{year}` and `{day}` are replaced. Each language also has `Prefix`, `FilePattern`, `FunctionPattern`, `Environment` and
`StartFailureHint`; see `NorthPoleOptions` for the defaults. To skip `uv run`'s startup overhead:

```sh
NorthPole__Languages__python__Command='{root}/.venv/bin/python {root}/Common/runners/python/aoc_runner.py' \
    dotnet run -- test '2025:*:py'
```

On Windows the interpreter is `{root}\.venv\Scripts\python.exe`.
