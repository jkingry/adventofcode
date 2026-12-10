//! Day 1: Report Repair

const std = @import("std");
const aoc = @import("aoc");

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var numbers: std.ArrayList(u32) = .empty;
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    while (lines.next()) |line| {
        try numbers.append(arena, try std.fmt.parseInt(u32, line, 10));
    }

    part1(numbers.items, output);
    part2(numbers.items, output);
}

fn part1(numbers: []const u32, output: *aoc.Output) void {
    for (numbers, 0..) |x, i| {
        for (numbers[i + 1 ..]) |y| {
            if (x + y == 2020) return output.write(1, x * y);
        }
    }
}

fn part2(numbers: []const u32, output: *aoc.Output) void {
    for (numbers, 0..) |x, i| {
        for (numbers[i + 1 ..], i + 1..) |y, j| {
            for (numbers[j + 1 ..]) |z| {
                if (x + y + z == 2020) return output.write(2, x * y * z);
            }
        }
    }
}
