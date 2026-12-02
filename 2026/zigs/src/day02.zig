const std = @import("std");

const input = @embedFile("inputs/day02.txt");
const colors = "roygbv";
const N = colors.len;
const print = std.debug.print;

fn p(c: u8) i32 {
    return @intCast(std.mem.findScalar(u8, colors, c).?);
}

fn solve(program: []const u8) i32 {
    var c: i32 = 0;
    var d: i32 = 0;
    for (program) |cmd| {
        const trg = p(cmd);
        var diff = trg - c;
        if (diff <= 0) diff += N;
        d += diff;
        c = trg;
    }
    return d;
}

pub fn main() !void {
    print("part_one {}\n", .{solve(std.mem.trimEnd(u8, input, "\n"))});
}

test "p(color)" {
    for (colors, 0..) |c, i| {
        try std.testing.expectEqual(@as(i32, @intCast(i)), p(c));
    }
}

test "part_one" {
    try std.testing.expectEqual(@as(i32, 11), solve("roygbv"));
    try std.testing.expectEqual(@as(i32, 30), solve("vbgyor"));
    try std.testing.expectEqual(@as(i32, 35), solve("vvvvvv"));
}
