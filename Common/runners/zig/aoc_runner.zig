//! Runs one Zig solution for the AdventOfCode.Cli harness, and times it. `build.zig` builds one
//! binary per day from this file, with that day's source imported as `day`.
//!
//! usage: <binary> <solution_path> <function_name> [--repeats N] [--bench]
//!                 [--min-time SEC] [--max-samples N]
//!
//! The arguments and the JSON Lines protocol match Common/runners/python/aoc_runner.py.
//! <solution_path> is ignored, as the solution is compiled in. See aoc.zig for the contract.

const std = @import("std");
const aoc = @import("aoc");
const day = @import("day");

const Io = std.Io;
const Allocator = std.mem.Allocator;

const protocol = 1;
const bench_warmup_ns = 250 * std.time.ns_per_ms;
const bench_warmup_runs = 3;
const bench_min_samples = 10;

const Solution = *const fn (Allocator, []const u8, *aoc.Output) anyerror!void;

const Args = struct {
    function: []const u8,
    repeats: usize = 1,
    bench: bool = false,
    min_time: f64 = 2.0,
    max_samples: usize = 1000,

    fn parse(argv: []const [:0]const u8) !Args {
        if (argv.len < 3) return error.MissingArguments;
        var args: Args = .{ .function = argv[2] };

        var i: usize = 3;
        while (i < argv.len) : (i += 1) {
            const name = argv[i];
            if (std.mem.eql(u8, name, "--bench")) {
                args.bench = true;
                continue;
            }

            i += 1;
            if (i == argv.len) return error.MissingArgumentValue;

            if (std.mem.eql(u8, name, "--repeats")) {
                args.repeats = try std.fmt.parseInt(usize, argv[i], 10);
            } else if (std.mem.eql(u8, name, "--min-time")) {
                args.min_time = try std.fmt.parseFloat(f64, argv[i]);
            } else if (std.mem.eql(u8, name, "--max-samples")) {
                args.max_samples = try std.fmt.parseInt(usize, argv[i], 10);
            } else {
                return error.UnknownArgument;
            }
        }

        if (args.repeats < 1 or args.max_samples < 1) return error.MustBeAtLeastOne;
        return args;
    }
};

/// The `pub fn run*` of the day with this name.
fn find(name: []const u8) ?Solution {
    inline for (comptime std.meta.declarations(day)) |decl| {
        if (comptime std.mem.startsWith(u8, decl, "run")) {
            if (std.mem.eql(u8, name, decl)) {
                return &struct {
                    fn call(arena: Allocator, input: []const u8, output: *aoc.Output) anyerror!void {
                        const result = @field(day, decl)(arena, input, output);
                        if (@typeInfo(@TypeOf(result)) == .error_union) try result;
                    }
                }.call;
            }
        }
    }
    return null;
}

const Runner = struct {
    io: Io,
    solution: Solution,
    input: []const u8,
    arena: std.heap.ArenaAllocator,

    fn call(self: *Runner, output: *aoc.Output) !void {
        // Reset outside of the timed region, keeping the memory for the next call.
        _ = self.arena.reset(.retain_capacity);
        try self.solution(self.arena.allocator(), self.input, output);
    }

    fn now(self: *Runner) Io.Timestamp {
        return Io.Clock.awake.now(self.io);
    }

    fn since(self: *Runner, start: Io.Timestamp) u64 {
        return @intCast(start.durationTo(self.now()).toNanoseconds());
    }

    fn timed(self: *Runner, output: *aoc.Output) !u64 {
        _ = self.arena.reset(.retain_capacity);
        const arena = self.arena.allocator();

        const start = self.now();
        try self.solution(arena, self.input, output);
        return self.since(start);
    }
};

const Timing = struct {
    repeats: usize,
    total_ns: u64,
    samples_ns: ?[]const u64 = null,
    alloc_bytes: ?usize = null,
};

fn measure(runner: *Runner, output: *aoc.Output, args: Args) !Timing {
    var discard: aoc.Output = .{};
    if (args.repeats > 1) try runner.call(&discard);

    var total: u64 = 0;
    for (0..args.repeats) |_| total += try runner.timed(output);
    return .{ .repeats = args.repeats, .total_ns = total };
}

fn benchmark(gpa: Allocator, runner: *Runner, output: *aoc.Output, args: Args) !Timing {
    var discard: aoc.Output = .{};
    var start = runner.now();
    var warmups: usize = 0;
    while (warmups < bench_warmup_runs or runner.since(start) < bench_warmup_ns) : (warmups += 1) {
        try runner.call(&discard);
    }

    var samples: std.ArrayList(u64) = .empty;
    var total: u64 = 0;
    start = runner.now();
    while (samples.items.len < args.max_samples and (samples.items.len < bench_min_samples or
        @as(f64, @floatFromInt(runner.since(start))) < args.min_time * std.time.ns_per_s))
    {
        const sample = try runner.timed(output);
        try samples.append(gpa, sample);
        total += sample;
    }

    // Counted in a separate run, to keep the counting out of the samples. This counts what the
    // solution asks the arena for, so memory taken from any other allocator is missed.
    _ = runner.arena.reset(.retain_capacity);
    var counting: std.testing.FailingAllocator = .init(runner.arena.allocator(), .{});
    try runner.solution(counting.allocator(), runner.input, &discard);

    return .{
        .repeats = samples.items.len,
        .total_ns = total,
        .samples_ns = samples.items,
        .alloc_bytes = counting.allocated_bytes,
    };
}

fn emit(writer: *Io.Writer, message: anytype) !void {
    try std.json.Stringify.value(message, .{ .emit_null_optional_fields = false }, writer);
    try writer.writeByte('\n');
    try writer.flush();
}

fn run(init: std.process.Init, writer: *Io.Writer) !void {
    const gpa = init.arena.allocator();
    const args = try Args.parse(try init.minimal.args.toSlice(gpa));

    var stdin_buffer: [4096]u8 = undefined;
    var stdin = Io.File.stdin().readerStreaming(init.io, &stdin_buffer);
    const input = try stdin.interface.allocRemaining(gpa, .unlimited);

    var runner: Runner = .{
        .io = init.io,
        .solution = find(args.function) orelse return error.UnknownFunctionRunZigBuild,
        .input = input,
        .arena = .init(std.heap.smp_allocator),
    };
    var output: aoc.Output = .{};

    const timing = if (args.bench)
        try benchmark(gpa, &runner, &output, args)
    else
        try measure(&runner, &output, args);

    if (output.failure) |failure| return failure;

    for (1..aoc.max_parts + 1) |part| {
        if (output.get(part)) |value| {
            try emit(writer, .{ .type = "output", .part = part, .value = value });
        }
    }
    try emit(writer, .{
        .type = "timing",
        .protocol = protocol,
        .repeats = timing.repeats,
        .total_ns = timing.total_ns,
        .samples_ns = timing.samples_ns,
        .alloc_bytes = timing.alloc_bytes,
    });
}

pub fn main(init: std.process.Init) !void {
    var stdout_buffer: [4096]u8 = undefined;
    var stdout = Io.File.stdout().writerStreaming(init.io, &stdout_buffer);
    const writer = &stdout.interface;

    run(init, writer) catch |err| {
        // The trace is only populated in builds with safety checks, such as -Doptimize=debug.
        if (@errorReturnTrace()) |trace| std.debug.dumpErrorReturnTrace(trace);
        try emit(writer, .{ .type = "error", .message = @errorName(err), .traceback = "" });
        std.process.exit(1);
    };
}
