const std = @import("std");
const input = @embedFile("inputs/day01-1.txt");

const N = 1000;
const Lines = std.mem.TokenIterator(u8, .scalar);

fn byFrequency(comptime op: std.math.CompareOperator) fn (*const [N]usize, usize, usize) bool {
    if (op != .lt and op != .gt) {
        @compileError("Invalid comparatos");
    }
    return struct {
        fn lessThan(freq: *const [N]usize, a: usize, b: usize) bool {
            return std.math.compare(freq[a], op, freq[b]);
        }
    }.lessThan;
}

fn solve(lines: *Lines, comptime op: std.math.CompareOperator) !usize {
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
    var lines = std.mem.tokenizeScalar(u8, input, '\n');
    std.debug.print("{}\n", .{try solve(&lines, .lt)});
}

test "part_one" {
    const sample_input = @embedFile("inputs/sample01-1.txt");
    var lines = std.mem.tokenizeScalar(u8, sample_input, '\n');
    try std.testing.expectEqual(@as(usize, 186276), try solve(&lines, .gt));
}

test "part_two" {
    const sample_input = @embedFile("inputs/sample01-1.txt");
    var lines = std.mem.tokenizeScalar(u8, sample_input, '\n');
    try std.testing.expectEqual(@as(usize, 193050), try solve(&lines, .lt));
}
