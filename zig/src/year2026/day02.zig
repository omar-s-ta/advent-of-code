const std = @import("std");
const aoc = @import("aoc");
const print = std.debug.print;

const input = aoc.resource("year2026/day02.txt");
const colors = "roygbv";
const N = colors.len;

fn colorIndex(c: u8) usize {
    return std.mem.findScalar(u8, colors, c).?;
}

fn dist(f: usize, t: usize) usize {
    return (t + N - f) % N;
}

fn solveOne(program: []const u8) usize {
    var pos: usize = 0;
    var total: usize = 0;
    for (program) |cmd| {
        const trg = colorIndex(cmd);
        const diff = dist(pos, trg);
        total += if (diff == 0) N else diff;
        pos = trg;
    }
    return total;
}

fn solveTwo(program: []const u8) usize {
    var freq: [N]usize = @splat(0);
    for (program) |cmd| freq[colorIndex(cmd)] += 1;

    var total: usize = N;
    for (freq) |f| {
        if (f > 0) total += (f - 1) * 6;
    }

    var pos: usize = 0;
    while (std.mem.findNone(usize, &freq, &.{0}) != null) {
        freq[pos] = 0;
        var best: usize = 0;
        var next = pos;
        for (0..N) |j| {
            if (freq[j] > 0 and dist(pos, j) > best) {
                best = dist(pos, j);
                next = j;
            }
        }
        total += best;
        pos = next;
    }
    return total;
}

pub fn main() !void {
    const program = std.mem.trimEnd(u8, input, "\n");
    print("part_one {}\n", .{solveOne(program)});
    print("part_two {}\n", .{solveTwo(program)});
}

test "colorIndex" {
    for (colors, 0..) |c, i| {
        try std.testing.expectEqual(i, colorIndex(c));
    }
}

test "part_one" {
    try std.testing.expectEqual(11, solveOne("roygbv"));
    try std.testing.expectEqual(30, solveOne("vbgyor"));
    try std.testing.expectEqual(35, solveOne("vvvvvv"));
}

test "part_two" {
    try std.testing.expectEqual(32, solveTwo("rybryb"));
    try std.testing.expectEqual(33, solveTwo("vrvbvg"));
    try std.testing.expectEqual(55, solveTwo("groovyyoyo"));
    try std.testing.expectEqual(103, solveTwo("roygbvroygbvroygbv"));
}

test "real input" {
    const program = std.mem.trimEnd(u8, input, "\n");
    try std.testing.expectEqual(3756, solveOne(program));
    try std.testing.expectEqual(6247, solveTwo(program));
}
