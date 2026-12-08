"""Day 1: Report Repair"""

import itertools
import sys


def run(input: bytes, output) -> None:
    text = input.decode("utf-8").splitlines()
    parse = map(int, text)
    for x, y in itertools.combinations(parse, 2):
        if x + y == 2020:
            output(1, str(x * y))
            break
    parse = map(int, text)
    for x, y, z in itertools.combinations(parse, 3):
        if x + y + z == 2020:
            output(2, str(x * y * z))
            break


if __name__ == "__main__":
    if sys.stdin.isatty():
        sys.exit("Error: No input piped to stdin.")

    data = sys.stdin.buffer.read()

    def output(part: int, result: str):
        print(f"Part: {part} Result: {result}")

    run(data, output)
