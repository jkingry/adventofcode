//! Day 1: Dusty Shed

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

fn product(entries: []const Entry) u64 {
    var total: u64 = 1;
    for (entries) |e| total *= e.number;
    return total;
}

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var map = try countNumbers(arena, input);
    defer map.deinit();

    var top3: [3]Entry = @splat(.{});
    var bottom3: [3]Entry = @splat(.{ .count = std.math.maxInt(u32) });

    var iterator = map.iterator();
    while (iterator.next()) |entry| {
        const item: Entry = .{ .number = entry.key_ptr.*, .count = entry.value_ptr.* };
        var top_candidate = item;
        var bottom_candidate = item;

        for (&top3) |*slot| {
            if (top_candidate.count > slot.count) {
                std.mem.swap(Entry, &top_candidate, slot);
            }
        }

        for (&bottom3) |*slot| {
            if (bottom_candidate.count < slot.count) {
                std.mem.swap(Entry, &bottom_candidate, slot);
            }
        }
    }

    output.write(1, product(&top3));
    output.write(2, product(&bottom3));
}

fn byCountDesc(_: void, a: Entry, b: Entry) bool {
    return a.count > b.count;
}

pub fn runSort(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var map = try countNumbers(arena, input);
    defer map.deinit();

    var entries: std.ArrayList(Entry) = try .initCapacity(arena, map.count());
    defer entries.deinit(arena);

    var iterator = map.iterator();
    while (iterator.next()) |entry| {
        entries.appendAssumeCapacity(.{ .number = entry.key_ptr.*, .count = entry.value_ptr.* });
    }

    std.mem.sort(Entry, entries.items, {}, byCountDesc);

    output.write(1, product(entries.items[0..3]));
    output.write(2, product(entries.items[entries.items.len - 3 ..]));
}

fn countNumbersArray(arena: std.mem.Allocator, input: []const u8) !std.AutoArrayHashMapUnmanaged(u32, u32) {
    var map: std.AutoArrayHashMapUnmanaged(u32, u32) = .empty;
    var lines = std.mem.tokenizeAny(u8, input, "\r\n");
    while (lines.next()) |line| {
        const put = try map.getOrPutValue(arena, try std.fmt.parseInt(u32, line, 10), 0);
        put.value_ptr.* += 1;
    }
    return map;
}

fn productValues(entries: []const u32) u64 {
    var total: u64 = 1;
    for (entries) |e| total *= e;
    return total;
}

pub fn runSortArray(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var map = try countNumbersArray(arena, input);
    defer map.deinit(arena);

    const ByValueDesc = struct {
        values: []const u32,
        pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
            return ctx.values[a] > ctx.values[b];
        }
    };

    map.entries.sortUnstable(ByValueDesc{ .values = map.values() });

    output.write(1, productValues(map.keys()[0..3]));
    output.write(2, productValues(map.keys()[map.count() - 3 ..]));
}
