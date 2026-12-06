const std = @import("std");
const print = std.debug.print;

const input = @embedFile("inputs/day04.txt");
const sample = @embedFile("inputs/sample04.txt");

const N = 6;
const S = 8;
const colors = "roygbv";

fn perCode(code: []const u8) usize {
    for (1..code.len + 1) |size| {
        var slot: [S]u8 = @splat('?');
        const ok = for (code, 0..) |c, i| {
            if (c == '?') continue;
            const color = &slot[i % size];
            if (color.* == '?') color.* = c else if (color.* != c) break false;
        } else true;

        if (ok) return size;
    }
    return 1;
}

fn solveOne(text: []const u8) usize {
    var barcodes = std.mem.tokenizeScalar(u8, text, '\n');
    var total: usize = 0;
    while (barcodes.next()) |code| {
        total += perCode(code);
    }
    return total;
}

pub fn main(init: std.process.Init) !void {
    _ = init;
    print("part one: {}\n", .{solveOne(input)});
}

test "sample part one" {
    try std.testing.expectEqual(16, solveOne(sample));
}

test "real input" {
    try std.testing.expectEqual(7902, solveOne(input));
}
