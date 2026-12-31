const std = @import("std");

fn currentYear(io: std.Io) u16 {
    const secs: u64 = @intCast(std.Io.Clock.real.now(io).toSeconds());
    const epoch_secs: std.time.epoch.EpochSeconds = .{ .secs = secs };
    return epoch_secs.getEpochDay().calculateYearDay().year;
}

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});
    const optimize = b.standardOptimizeOption(.{});

    const default_year = currentYear(b.graph.io);
    const year = b.option(u16, "year", b.fmt("Year to run/test/scaffold (default: {d})", .{default_year})) orelse default_year;
    const day = b.option(u8, "day", "Day to run/test/scaffold (default: 1)") orelse 1;
    const name = b.fmt("day{d:0>2}", .{day});

    const aoc = b.createModule(.{
        .root_source_file = b.path("aoc.zig"),
        .target = target,
        .optimize = optimize,
    });

    const mod = b.createModule(.{
        .root_source_file = b.path(b.fmt("src/year{d}/{s}.zig", .{ year, name })),
        .target = target,
        .optimize = optimize,
        .imports = &.{.{ .name = "aoc", .module = aoc }},
    });

    const exe = b.addExecutable(.{
        .name = name,
        .root_module = mod,
    });

    const run_step = b.step("run", "Run the selected year and day");
    const run_cmd = b.addRunArtifact(exe);
    run_step.dependOn(&run_cmd.step);

    const test_step = b.step("test", "Test the selected year and day");
    const run_mod_tests = b.addRunArtifact(b.addTest(.{ .root_module = mod }));
    test_step.dependOn(&run_mod_tests.step);

    const test_aoc_step = b.step("test-aoc", "Test shared aoc helpers");
    const run_aoc_tests = b.addRunArtifact(b.addTest(.{ .root_module = aoc }));
    test_aoc_step.dependOn(&run_aoc_tests.step);

    const nn = b.fmt("{d:0>2}", .{day});
    const new_day_step = b.step("new", "Scaffold src/yearYYYY/dayNN.zig and resources/yearYYYY/{dayNN,sampleNN-*}.txt");
    const new_day_cmd = b.addSystemCommand(&.{
        "bash", "-c",
        b.fmt(
            \\set -euo pipefail
            \\mkdir -p src/year{0d} resources/year{0d}
            \\[[ ! -e src/year{0d}/day{1s}.zig ]] || {{ echo "src/year{0d}/day{1s}.zig already exists"; exit 1; }}
            \\sed -e 's/YYYY/{0d}/g' -e 's/NN/{1s}/g' src/template.zig > src/year{0d}/day{1s}.zig
            \\touch resources/year{0d}/day{1s}.txt resources/year{0d}/sample{1s}-1.txt resources/year{0d}/sample{1s}-2.txt
            \\echo "created src/year{0d}/day{1s}.zig and resources/year{0d}/{{day{1s},sample{1s}-1,sample{1s}-2}}.txt"
        , .{ year, nn }),
    });
    new_day_cmd.has_side_effects = true;
    new_day_step.dependOn(&new_day_cmd.step);
}
