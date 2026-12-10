//! Builds the Zig solutions in `<year>/zig/dayNN.zig`, one binary per day, into `zig-out/bin`.
//!
//!   zig build                     every day
//!   zig build 2020-day01          one day
//!   zig build -Doptimize=debug    with safety checks (the default is fast)

const std = @import("std");

pub fn build(b: *std.Build) !void {
    const io = b.graph.io;
    const target = b.standardTargetOptions(.{});
    const optimize = b.option(std.lang.Optimize, "optimize", "debug, safe, fast (default) or small") orelse .fast;
    const aoc = b.createModule(.{ .root_source_file = b.path("Common/runners/zig/aoc.zig") });

    var root = try b.root.openDir(io, ".", .{ .iterate = true });
    defer root.close(io);

    // Reconfigure when a year, a zig folder or a day is added or removed.
    b.dependOnDirectoryContents(b.path("."));

    var years = root.iterate();
    while (try years.next(io)) |year| {
        if (year.kind != .directory or !isYear(year.name)) continue;

        b.dependOnDirectoryContents(b.path(year.name));
        const folder = b.fmt("{s}/zig", .{year.name});

        var days = root.openDir(io, folder, .{ .iterate = true }) catch |err| switch (err) {
            error.FileNotFound => continue,
            else => return err,
        };
        defer days.close(io);

        b.dependOnDirectoryContents(b.path(folder));

        var files = days.iterate();
        while (try files.next(io)) |file| {
            const number = dayNumber(file.name) orelse continue;

            const exe = b.addExecutable(.{
                .name = b.fmt("{s}_day{s}", .{ year.name, number }),
                .root_module = b.createModule(.{
                    .root_source_file = b.path("Common/runners/zig/aoc_runner.zig"),
                    .target = target,
                    .optimize = optimize,
                    .imports = &.{
                        .{ .name = "aoc", .module = aoc },
                        .{ .name = "day", .module = b.createModule(.{
                            .root_source_file = b.path(b.fmt("{s}/{s}", .{ folder, file.name })),
                            .imports = &.{.{ .name = "aoc", .module = aoc }},
                        }) },
                    },
                }),
            });

            const install = &b.addInstallArtifact(exe, .{}).step;
            b.getInstallStep().dependOn(install);
            b.step(
                b.fmt("{s}-day{s}", .{ year.name, number }),
                b.fmt("Build {s} day {s}", .{ year.name, number }),
            ).dependOn(install);
        }
    }
}

fn isYear(name: []const u8) bool {
    return name.len == 4 and std.mem.startsWith(u8, name, "20") and
        std.ascii.isDigit(name[2]) and std.ascii.isDigit(name[3]);
}

/// The two digits of `dayNN.zig`, with `day` in any case.
fn dayNumber(name: []const u8) ?[]const u8 {
    if (name.len != "dayNN.zig".len) return null;
    if (!std.ascii.eqlIgnoreCase(name[0..3], "day") or !std.mem.endsWith(u8, name, ".zig")) return null;
    if (!std.ascii.isDigit(name[3]) or !std.ascii.isDigit(name[4])) return null;
    return name[3..5];
}
