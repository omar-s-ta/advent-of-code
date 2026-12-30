const std = @import("std");
const aoc = @import("aoc");
const input = aoc.resource("year2026/day01.txt");
const sample = aoc.resource("year2026/sample01.txt");

const N = 1000;

fn byFrequency(comptime op: std.math.CompareOperator) fn (*const [N]usize, usize, usize) bool {
    return struct {
        fn lessThan(freq: *const [N]usize, a: usize, b: usize) bool {
            return std.math.compare(freq[a], op, freq[b]);
        }
    }.lessThan;
}

fn solve(text: []const u8, comptime op: std.math.CompareOperator) !usize {
    var lines = std.mem.tokenizeScalar(u8, text, '\n');
    var freq: [N]usize = @splat(0);
    while (lines.next()) |line| {
        const v = try std.fmt.parseInt(usize, line, 10);
        freq[v] += 1;
    }
    var seen: [N]usize = undefined;
    var count: usize = 0;
    for (freq, 0..) |f, i| {
        if (f > 0) {
            seen[count] = i;
            count += 1;
        }
    }
    const indices = seen[0..count];
    std.mem.sort(usize, indices, &freq, byFrequency(op));
    return indices[0] * indices[1] * indices[2];
}

pub fn main() !void {
    std.debug.print("part one: {}\n", .{try solve(input, .gt)});
    std.debug.print("part two: {}\n", .{try solve(input, .lt)});
}

test "part_one" {
    try std.testing.expectEqual(@as(usize, 186276), try solve(sample, .gt));
}

test "part_two" {
    try std.testing.expectEqual(@as(usize, 193050), try solve(sample, .lt));
}
