const std = @import("std");
const input = @embedFile("inputs/day01-1.txt");

const N = 1000;

const indices: [N]usize = blk: {
    var arr: [N]usize = undefined;
    for (&arr, 0..) |*at, i| at.* = i;
    break :blk arr;
};

const Lines = std.mem.TokenIterator(u8, .scalar);

fn moreFrequent(freq: *const [N]usize, a: usize, b: usize) bool {
    return freq[a] > freq[b];
}

fn part_one(lines: *Lines) !usize {
    var freq: [N]usize = @splat(0);
    var values = indices;
    while (lines.next()) |line| {
        const v = try std.fmt.parseInt(usize, line, 10);
        freq[v] += 1;
    }
    std.mem.sort(usize, &values, &freq, moreFrequent);
    return values[0] * values[1] * values[2];
}

pub fn main() !void {
    var lines = std.mem.tokenizeScalar(u8, input, '\n');
    std.debug.print("{}\n", .{try part_one(&lines)});
}

test "part_one" {
    const sample_input = @embedFile("inputs/sample01-1.txt");
    var lines = std.mem.tokenizeScalar(u8, sample_input, '\n');
    try std.testing.expectEqual(@as(usize, 186276), try part_one(&lines));
}
