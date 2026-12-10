//! Day 2: Fulminating Farmland

const std = @import("std");
const aoc = @import("aoc");

const Entry = struct { number: u32 = 0, count: u32 = 0 };

fn countNumbers(arena: std.mem.Allocator, input: []const u8) !std.AutoHashMap(u32, u32) {
    var map: std.AutoHashMap(u32, u32) = .init(arena);
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    while (lines.next()) |line| {
        const put = try map.getOrPutValue(try std.fmt.parseInt(u32, line, 10), 0);
        put.value_ptr.* += 1;
    }
    return map;
}

fn distance(a: u8, b: u8) u8 {
    return (b + 5 - a) % 6 + 1;
}

fn maxTotalDistance(current_position: u8, colour_counts: *std.AutoHashMap(u8, u32)) u32 {
    if (colour_counts.count() == 0) return 0;

    var iterator = colour_counts.iterator();
    var max_distance: u8 = 0;
    var max_key: u8 = 0;
    var colour_count: u32 = 0;

    while (iterator.next()) |entry| {
        const d = distance(current_position, entry.key_ptr.*);
        if (d > max_distance) {
            max_distance = d;
            max_key = entry.key_ptr.*;
            colour_count = entry.value_ptr.*;
        }
    }
    _ = colour_counts.remove(max_key);

    return max_distance + (6 * (colour_count - 1)) + maxTotalDistance(max_key, colour_counts);
}

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var total_distance: u32 = 0;
    var p1: u8 = 0;

    var map: std.AutoHashMap(u8, u32) = .init(arena);
    defer map.deinit();

    for (input) |c| {
        const p2: u8 = for ("roygbv", 0..) |v, i| {
            if (c == v) break @intCast(i);
        } else continue;
        total_distance += distance(p1, p2);
        p1 = p2;

        const put = try map.getOrPutValue(p2, 0);
        put.value_ptr.* += 1;
    }

    output.write(1, total_distance);
    output.write(2, maxTotalDistance(0, &map));
}
