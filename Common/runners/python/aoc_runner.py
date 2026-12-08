"""Runs one Python solution for the AdventOfCode.Cli harness, and times it.

usage: aoc_runner.py <solution_path> <function_name> [--repeats N] [--bench]
                     [--min-time SEC] [--max-samples N] [--no-gc]

Solution contract
-----------------
A solution is any top-level function whose name starts with ``run``, in a file
named ``<year>/python/DayNN.py``::

    # 2025/python/Day01.py
    def run(input: bytes, output):
        lines = input.splitlines()
        output(1, part1(lines))
        output(2, part2(lines))

``input`` is the raw puzzle input. Call ``output(part, value)`` once per part.
Only the calls to the function are timed: interpreter startup, imports and any
other module-level work are not.

Protocol
--------
The input is read from stdin. One JSON object per line is written to stdout;
anything the solution prints goes to stderr.

    {"type": "output", "part": 1, "value": "1234"}
    {"type": "timing", "protocol": 1, "repeats": 10, "total_ns": 123, "samples_ns": [...]}
    {"type": "error", "message": "...", "traceback": "..."}

``samples_ns`` is only present with ``--bench``.
"""

import argparse
import gc
import importlib.util
import json
import os
import sys
import time
import traceback
from collections.abc import Callable
from enum import StrEnum
from io import TextIOWrapper
from typing import Literal, NotRequired, TypedDict

PROTOCOL = 1
BENCH_WARMUP_NS = 250_000_000
BENCH_WARMUP_RUNS = 3
BENCH_MIN_SAMPLES = 10


class MessageType(StrEnum):
    ERROR = "error"
    TIMING = "timing"
    OUTPUT = "output"


class OutputMessage(TypedDict):
    type: Literal[MessageType.OUTPUT]
    part: int
    value: str


class Timing(TypedDict):
    repeats: int
    total_ns: int
    samples_ns: NotRequired[list[int]]


class TimingMessage(Timing):
    type: Literal[MessageType.TIMING]
    protocol: int


class ErrorMessage(TypedDict):
    type: Literal[MessageType.ERROR]
    message: str
    traceback: str


type Message = OutputMessage | TimingMessage | ErrorMessage
type Output = Callable[[int, object], None]
type Solution = Callable[[bytes, Output], None]


class Args(argparse.Namespace):
    solution_path: str
    function_name: str
    repeats: int
    bench: bool
    min_time: float
    max_samples: int
    no_gc: bool


def claim_stdout() -> TextIOWrapper:
    """Keeps the real stdout for the protocol and points everything else at stderr.

    The file descriptor is redirected too, so that child processes and C
    extensions cannot write into the protocol stream.
    """
    sys.stdout.flush()
    proto = os.fdopen(os.dup(sys.stdout.fileno()), "w", encoding="utf-8", newline="\n")
    os.dup2(sys.stderr.fileno(), sys.stdout.fileno())
    sys.stdout = sys.stderr
    return proto


def emit(proto: TextIOWrapper, message: Message) -> None:
    proto.write(json.dumps(message) + "\n")
    proto.flush()


def load(solution_path: str, function_name: str) -> Solution:
    solution_path = os.path.abspath(solution_path)
    common = os.path.normpath(
        os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "python")
    )
    sys.path[:0] = [os.path.dirname(solution_path), common]

    spec = importlib.util.spec_from_file_location("aoc_solution", solution_path)
    if spec is None or spec.loader is None:
        raise ImportError(f"cannot load {solution_path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return getattr(module, function_name)


def discard(part: int, value: object) -> None:
    pass


def timed(run: Solution, data: bytes, output: Output, no_gc: bool) -> int:
    if no_gc:
        gc.disable()
    try:
        start = time.perf_counter_ns()
        run(data, output)
        return time.perf_counter_ns() - start
    finally:
        if no_gc:
            gc.enable()


def measure(run: Solution, data: bytes, output: Output, args: Args) -> Timing:
    if args.repeats > 1:
        run(data, discard)
    total = sum(timed(run, data, output, args.no_gc) for _ in range(args.repeats))
    return {"repeats": args.repeats, "total_ns": total}


def benchmark(run: Solution, data: bytes, output: Output, args: Args) -> Timing:
    start = time.perf_counter_ns()
    warmups = 0
    while (
        warmups < BENCH_WARMUP_RUNS or time.perf_counter_ns() - start < BENCH_WARMUP_NS
    ):
        run(data, discard)
        warmups += 1

    samples: list[int] = []
    start = time.perf_counter_ns()
    while len(samples) < args.max_samples and (
        len(samples) < BENCH_MIN_SAMPLES
        or time.perf_counter_ns() - start < args.min_time * 1e9
    ):
        samples.append(timed(run, data, output, args.no_gc))

    return {"repeats": len(samples), "total_ns": sum(samples), "samples_ns": samples}


def positive_int(text: str) -> int:
    value = int(text)
    if value < 1:
        raise argparse.ArgumentTypeError("must be at least 1")
    return value


def parse_args() -> Args:
    parser = argparse.ArgumentParser(
        description="Run and time one Advent of Code solution."
    )
    parser.add_argument("solution_path")
    parser.add_argument("function_name")
    parser.add_argument("--repeats", type=positive_int, default=1)
    parser.add_argument("--bench", action="store_true")
    parser.add_argument("--min-time", type=float, default=2.0)
    parser.add_argument("--max-samples", type=positive_int, default=1000)
    parser.add_argument(
        "--no-gc",
        action="store_true",
        help="disable the garbage collector while timing",
    )
    return parser.parse_args(namespace=Args())


def main() -> None:
    args = parse_args()
    proto = claim_stdout()
    try:
        data = sys.stdin.buffer.read()
        run = load(args.solution_path, args.function_name)

        outputs: dict[int, str] = {}

        def output(part: int, value: object) -> None:
            outputs[part] = str(value)

        timing = (benchmark if args.bench else measure)(run, data, output, args)

        for part, value in sorted(outputs.items()):
            emit(proto, {"type": MessageType.OUTPUT, "part": part, "value": value})
        emit(proto, {"type": MessageType.TIMING, "protocol": PROTOCOL, **timing})
    except KeyboardInterrupt:
        raise
    # Anything a solution raises, SystemExit included, must be reported to the harness.
    except BaseException as ex:  # noqa: BLE001
        emit(
            proto,
            {
                "type": MessageType.ERROR,
                "message": f"{type(ex).__name__}: {ex}",
                "traceback": traceback.format_exc(),
            },
        )
        sys.exit(1)


if __name__ == "__main__":
    main()
