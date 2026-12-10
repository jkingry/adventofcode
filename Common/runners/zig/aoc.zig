//! What a Zig solution imports as `aoc`.
//!
//! A solution is any `pub fn run*` in `<year>/zig/dayNN.zig`:
//!
//!     const std = @import("std");
//!     const aoc = @import("aoc");
//!
//!     pub fn run(arena: std.mem.Allocator, input: []const u8, output: *aoc.Output) !void {
//!         output.write(1, part1);
//!         output.write(2, part2);
//!     }
//!
//! `arena` is reset between calls. Build with `zig build`. Use `std.debug.print` for
//! debugging: stdout belongs to the runner's protocol.

const std = @import("std");

pub const max_parts = 8;
pub const max_value_len = 1024;

/// Collects the answers. Writing a part again replaces it.
pub const Output = struct {
    buffers: [max_parts][max_value_len]u8 = undefined,
    lengths: [max_parts]?usize = @splat(null),
    /// Set if a write was rejected, which the runner reports as an error.
    failure: ?error{ PartOutOfRange, ValueTooLong } = null,

    /// `value` is an integer or a string. It is copied, so it may live in the arena.
    pub fn write(self: *Output, part: usize, value: anytype) void {
        if (part < 1 or part > max_parts) {
            self.failure = error.PartOutOfRange;
            return;
        }

        const format = switch (@typeInfo(@TypeOf(value))) {
            .int, .comptime_int => "{d}",
            else => "{s}",
        };
        var writer: std.Io.Writer = .fixed(&self.buffers[part - 1]);
        writer.print(format, .{value}) catch {
            self.failure = error.ValueTooLong;
            return;
        };
        self.lengths[part - 1] = writer.end;
    }

    pub fn get(self: *const Output, part: usize) ?[]const u8 {
        const length = self.lengths[part - 1] orelse return null;
        return self.buffers[part - 1][0..length];
    }
};
