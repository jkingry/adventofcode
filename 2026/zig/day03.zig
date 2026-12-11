//! Day 3: Foggy Forest

const std = @import("std");
const aoc = @import("aoc");

const Point = struct { row: u8, col: u8 };

pub fn runHash(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    try hashCountTrees(arena, input, output, false);
}

pub fn runHashInit(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    try hashCountTrees(arena, input, output, true);
}

fn hashCountTrees(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output, init: bool) !void {
    var map: std.AutoHashMap(Point, bool) = .init(arena);
    if (init) try map.ensureTotalCapacity(8000);
    defer map.deinit();

    var row: u8 = 0;
    var col: u8 = 0;
    var size: u8 = 0;

    for (input) |c| {
        if (c == '#') {
            try map.put(.{ .row = row, .col = col }, true);
        } else if (c == '\n') {
            row += 1;
            col = 0;
            continue;
        }

        col += 1;
        if (col > size) {
            size = col;
        }
    }

    var box_count: u32 = 0;
    var rotate_box_count: u32 = 0;

    var iterator = map.keyIterator();
    while (iterator.next()) |entry| {
        const r = entry.row;
        const c = entry.col;

        const max_dr = @min(c + 1, size - r);

        for (0..max_dr) |idr| {
            const dr: u8 = @intCast(idr);
            const max_dc = @min(size - c, size - dr, size - r - dr);
            for (1..max_dc) |idc| {
                const dc: u8 = @intCast(idc);
                if (map.contains(.{ .row = r + dr, .col = c + dc }) and map.contains(.{ .row = r + dr + dc, .col = c + dc - dr }) and map.contains(.{ .row = r + dc, .col = c - dr })) {
                    rotate_box_count += 1;
                    if (dr == 0) {
                        box_count += 1;
                    }
                }
            }
        }
    }

    output.write(1, box_count);
    output.write(2, rotate_box_count);
}

pub fn Matrix(comptime T: type) type {
    return struct {
        const Self = @This();

        rows: usize,
        cols: usize,
        data: []T,
        allocator: std.mem.Allocator,

        /// Allocates a new matrix initialized to zero (or a default value)
        pub fn init(allocator: std.mem.Allocator, rows: usize, cols: usize, init_value: T) !Self {
            const data = try allocator.alloc(T, rows * cols);
            @memset(data, init_value); // Zero-initialize memory
            return Self{
                .rows = rows,
                .cols = cols,
                .data = data,
                .allocator = allocator,
            };
        }

        /// Frees the underlying 1D slice
        pub fn deinit(self: *Self) void {
            self.allocator.free(self.data);
            self.* = undefined;
        }

        /// Read a value at (row, col)
        pub fn get(self: Self, row: usize, col: usize) T {
            std.debug.assert(row < self.rows and col < self.cols);
            return self.data[row * self.cols + col];
        }

        pub fn set(self: Self, row: usize, col: usize, value: T) void {
            std.debug.assert(row < self.rows and col < self.cols);
            self.data[row * self.cols + col] = value;
        }
    };
}

pub fn runMatrix(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var size: u8 = 0;

    for (input) |c| {
        if (c == '\n') {
            break;
        }
        size += 1;
    }

    var map: Matrix(bool) = try .init(arena, size, size, false);
    defer map.deinit();

    var row: u8 = 0;
    var col: u8 = 0;

    for (input) |c| {
        if (c == '#') {
            map.set(row, col, true);
        } else if (c == '\n') {
            row += 1;
            col = 0;
            continue;
        }

        col += 1;
    }

    var box_count: u32 = 0;
    var rotate_box_count: u32 = 0;

    for (0..size) |r| {
        for (0..size) |c| {
            if (!map.get(r, c)) continue;

            const max_dr = @min(c + 1, size - r);

            for (0..max_dr) |idr| {
                const dr: u8 = @intCast(idr);
                const max_dc = @min(size - c, size - dr, size - r - dr);
                for (1..max_dc) |idc| {
                    const dc: u8 = @intCast(idc);
                    if (map.get(r + dr, c + dc) and map.get(r + dr + dc, c + dc - dr) and map.get(r + dc, c - dr)) {
                        rotate_box_count += 1;
                        if (dr == 0) {
                            box_count += 1;
                        }
                    }
                }
            }
        }
    }

    output.write(1, box_count);
    output.write(2, rotate_box_count);
}
