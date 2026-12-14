//! Day 4: Perilous Pier

const std = @import("std");
const aoc = @import("aoc");

fn replaceDigit(a: u32, b: u32, n: u32) u32 {
    const digit = @mod(n, 10);
    const swapped = if (digit == a) b else digit;

    return if (n < 10) swapped else replaceDigit(a, b, n / 10) * 10 + swapped;
}

fn toOctal(n: u32) u32 {
    const digit = @mod(n, 8);
    return if (n < 8) digit else toOctal(n / 8) * 10 + digit;
}

const Day05Errors = error{InvalidToken};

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

    pub fn parse(token: []const u8) !Button {
        if (token.len < 3 or token[0] != '[' or token[token.len - 1] != ']') {
            std.debug.print("error: <{s}>", .{token});
            return error.InvalidToken;
        }

        const inner = token[1 .. token.len - 1];
        return switch (inner[0]) {
            '*' => .{ .multiply = inner[1] - '0' },
            '/' => .{ .divide = inner[1] - '0' },
            'o' => .octal,
            'b' => .backspace,
            '0'...'9' => if (inner.len > 1 and inner[1] == '-')
                .{ .replace = .{ inner[0] - '0', inner[3] - '0' } }
            else
                .{ .append = inner[0] - '0' },
            else => error.InvalidToken,
        };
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
            const newValue = b.apply(item.value);
            const newButtonsPressed = item.buttonsPressed + 1;

            if (newValue < 10000 and (newButtonsPressed <= 3 or !visited.contains(newValue))) {
                if (newButtonsPressed <= 3 and !visited3.contains(newValue)) {
                    try visited3.put(newValue, {});
                }
                try visited.put(newValue, {});
                var newItem = try arena.create(QueueItem);
                newItem.buttonsPressed = newButtonsPressed;
                newItem.value = newValue;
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
