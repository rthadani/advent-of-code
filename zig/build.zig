const std = @import("std");

const year = "2026";
const last_day = 12;

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});
    const optimize = b.standardOptimizeOption(.{});

    var day: u32 = 1;
    while (day <= last_day) : (day += 1) {
        const name = b.fmt("day{d}", .{day});
        const source = b.fmt("src/{s}/{s}.zig", .{ year, name });

        const mod = b.createModule(.{
            .root_source_file = b.path(source),
            .target = target,
            .optimize = optimize,
        });

        const exe = b.addExecutable(.{ .name = name, .root_module = mod });

        const run_cmd = b.addRunArtifact(exe);
        // Days open their input relative to the source directory
        run_cmd.setCwd(b.path("src/" ++ year));
        run_cmd.addPassthruArgs();
        // Input files are not tracked by the cache, so always rerun
        run_cmd.has_side_effects = true;
        b.step(name, b.fmt("Run {s}", .{source})).dependOn(&run_cmd.step);

        const tests = b.addTest(.{ .root_module = mod });
        const test_step = b.step(b.fmt("test_{s}", .{name}), b.fmt("Test {s}", .{source}));
        test_step.dependOn(&b.addRunArtifact(tests).step);
    }
}
