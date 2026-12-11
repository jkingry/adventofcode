//! Day 4: Perilous Pier

const std = @import("std");
const aoc = @import("aoc");

fn findMinProgramSize(program: []u8, line: []const u8) usize {
    outer: for (1..line.len) |size| {
        @memset(program[0..size], '?');
        var slot: usize = 0;
        for (line) |c| {
            defer slot = if (slot + 1 == size) 0 else slot + 1;
            if (c == '?' or c == program[slot]) continue;
            if (program[slot] != '?') continue :outer;
            program[slot] = c;
        }
        return size;
    }
    return line.len;
}

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    const program = try arena.alloc(u8, input.len);
    var full_barcode: std.ArrayList(u8) = try .initCapacity(arena, input.len);

    var total: usize = 0;
    var lines = std.mem.tokenizeAny(u8, input, "\n");
    while (lines.next()) |line| {
        total += findMinProgramSize(program, line);
        full_barcode.appendSliceAssumeCapacity(line);
    }
    output.write(1, total);
    output.write(2, findMinProgramSize(program, full_barcode.items));
}
