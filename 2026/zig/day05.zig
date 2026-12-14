//! Day 5: Rhythmic Factory

const std = @import("std");
const aoc = @import("aoc");

fn replaceDigit(a: u32, b: u32, n: u32) u32 {
    const digit = n % 10;
    const swapped = if (digit == a) b else digit;

    return if (n < 10) swapped else replaceDigit(a, b, n / 10) * 10 + swapped;
}

fn toOctal(n: u32) u32 {
    const digit = n % 8;
    return if (n < 8) digit else toOctal(n / 8) * 10 + digit;
}

const ParseError = error{InvalidToken};

fn parseDigit(c: u8) ParseError!u32 {
    return std.fmt.charToDigit(c, 10) catch error.InvalidToken;
}

const Button = union(enum) {
    append: u32,
    multiply: u32,
    divide: u32,
    replace: struct { u32, u32 },
    octal,
    backspace,
    pub fn apply(self: Button, n: u32) u32 {
        return switch (self) {
            .append => |v| (n * 10) + v,
            .multiply => |v| n * v,
            .divide => |v| n / v,
            .backspace => n / 10,
            .octal => toOctal(n),
            .replace => |tuple| replaceDigit(tuple[0], tuple[1], n),
        };
    }

    pub fn parse(token: []const u8) ParseError!Button {
        if (token.len < 3 or token[0] != '[' or token[token.len - 1] != ']') {
            return error.InvalidToken;
        }
        const inner = token[1 .. token.len - 1];

        if (std.mem.eql(u8, inner, "oct")) return .octal;
        if (std.mem.eql(u8, inner, "bksp")) return .backspace;

        switch (inner.len) {
            1 => return .{ .append = try parseDigit(inner[0]) },
            2 => {
                const value = try parseDigit(inner[1]);
                return switch (inner[0]) {
                    '*' => .{ .multiply = value },
                    '/' => if (value == 0) error.InvalidToken else .{ .divide = value },
                    else => error.InvalidToken,
                };
            },
            4 => {
                if (!std.mem.eql(u8, inner[1..3], "->")) return error.InvalidToken;
                return .{ .replace = .{ try parseDigit(inner[0]), try parseDigit(inner[3]) } };
            },
            else => return error.InvalidToken,
        }
    }
};

const QueueItem = struct {
    buttonsPressed: u32,
    value: u32,
    node: std.DoublyLinkedList.Node = .{},

    fn fromNode(node: *std.DoublyLinkedList.Node) *QueueItem {
        return @fieldParentPtr("node", node);
    }
};

pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var lines = std.mem.tokenizeAny(u8, input, " \n");
    var buttons: std.ArrayList(Button) = .empty;

    while (lines.next()) |line| {
        const button = try Button.parse(line);
        try buttons.append(arena, button);
    }

    var visited: std.AutoHashMap(u32, void) = .init(arena);
    var visited3: std.AutoHashMap(u32, void) = .init(arena);

    var queue: std.DoublyLinkedList = .{};
    var first = QueueItem{ .buttonsPressed = 0, .value = 0 };
    queue.append(&first.node);
    while (queue.popFirst()) |node| {
        const item = QueueItem.fromNode(node);

        for (buttons.items) |b| {
            const new_value = b.apply(item.value);
            const new_button_pressed = item.buttonsPressed + 1;

            if (new_value < 10000 and (new_button_pressed <= 3 or !visited.contains(new_value))) {
                if (new_button_pressed <= 3 and !visited3.contains(new_value)) {
                    try visited3.put(new_value, {});
                }
                try visited.put(new_value, {});
                const newItem = try arena.create(QueueItem);
                newItem.* = .{ .buttonsPressed = new_button_pressed, .value = new_value };
                queue.append(&newItem.node);
            }
        }
    }
    var total3: u32 = 0;
    var iterator3 = visited3.keyIterator();
    while (iterator3.next()) |entry| {
        total3 += entry.*;
    }
    output.write(1, total3);

    var total: u32 = 0;
    var iterator = visited.keyIterator();
    while (iterator.next()) |entry| {
        total += entry.*;
    }

    output.write(2, total);
}

pub fn runList(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var lines = std.mem.tokenizeAny(u8, input, " \n");
    var buttons: std.ArrayList(Button) = .empty;

    while (lines.next()) |line| {
        const button = try Button.parse(line);
        try buttons.append(arena, button);
    }

    var visited: std.AutoHashMap(u32, void) = .init(arena);
    var visited3: std.AutoHashMap(u32, void) = .init(arena);

    var queue: std.ArrayList(struct { u32, u32 }) = try .initCapacity(arena, 1000);
    queue.appendAssumeCapacity(.{ 0, 0 });
    while (queue.items.len > 0) {
        const buttonsPressed, const value = queue.swapRemove(0);

        for (buttons.items) |b| {
            const new_value = b.apply(value);
            const new_button_pressed = buttonsPressed + 1;

            if (new_value < 10000 and (new_button_pressed <= 3 or !visited.contains(new_value))) {
                if (new_button_pressed <= 3 and !visited3.contains(new_value)) {
                    try visited3.put(new_value, {});
                }
                try visited.put(new_value, {});
                try queue.append(arena, .{ new_button_pressed, new_value });
            }
        }
    }
    var total3: u32 = 0;
    var iterator3 = visited3.keyIterator();
    while (iterator3.next()) |entry| {
        total3 += entry.*;
    }
    output.write(1, total3);

    var total: u32 = 0;
    var iterator = visited.keyIterator();
    while (iterator.next()) |entry| {
        total += entry.*;
    }

    output.write(2, total);
}

pub fn runBitSet(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
    var lines = std.mem.tokenizeAny(u8, input, " \n");
    var buttons: std.ArrayList(Button) = .empty;

    while (lines.next()) |line| {
        const button = try Button.parse(line);
        try buttons.append(arena, button);
    }

    const limit = 10_000;

    // Reverted to `bit_set.Dynamic` from `bit_set.Static` as `isSet` ends up passing the full
    // array by value, which costs 0.5 ms

    var seen: std.bit_set.Dynamic = try .initEmpty(arena, limit);
    defer seen.deinit(arena);

    var queue: std.Deque(struct { value: u32, presses: u32 }) = .empty;
    var part1: u32 = 0;
    var part2: u32 = 0;

    seen.set(0);
    try queue.pushBack(arena, .{ .value = 0, .presses = 0 });
    while (queue.popFront()) |item| {
        for (buttons.items) |b| {
            const value = b.apply(item.value);
            if (value >= limit or seen.isSet(value)) continue;
            seen.set(value);
            const presses = item.presses + 1;
            if (presses <= 3) part1 += value;
            part2 += value;
            try queue.pushBack(arena, .{ .value = value, .presses = presses });
        }
    }

    output.write(1, part1);
    output.write(2, part2);
}
