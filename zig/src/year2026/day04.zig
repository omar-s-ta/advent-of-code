const std = @import("std");
const aoc = @import("aoc");
const print = std.debug.print;

const input = aoc.resource("year2026/day04.txt");
const sample1 = aoc.resource("year2026/sample04.txt");
const sample2 = aoc.resource("year2026/sample04-2.txt");

fn perCode(allocator: std.mem.Allocator, code: []const u8) !usize {
    var slot = try allocator.alloc(u8, code.len);
    defer allocator.free(slot);

    for (1..code.len + 1) |size| {
        @memset(slot[0..size], '?');
        const ok = for (code, 0..) |c, i| {
            if (c == '?') continue;
            const color = &slot[i % size];
            if (color.* == '?') color.* = c else if (color.* != c) break false;
        } else true;

        if (ok) return size;
    }
    return 1;
}

fn solveOne(allocator: std.mem.Allocator, text: []const u8) !usize {
    var barcodes = std.mem.tokenizeScalar(u8, text, '\n');
    var total: usize = 0;
    while (barcodes.next()) |code| {
        total += try perCode(allocator, code);
    }
    return total;
}

fn solveTwo(allocator: std.mem.Allocator, text: []const u8) !usize {
    const flat = try std.mem.replaceOwned(u8, allocator, text, "\n", "");
    defer allocator.free(flat);
    return try perCode(allocator, flat);
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    print("part one: {}\n", .{try solveOne(gpa, input)});
    print("part two: {}\n", .{try solveTwo(gpa, input)});
}

test "sample part one" {
    try std.testing.expectEqual(16, try solveOne(std.testing.allocator, sample1));
}

test "sample part two" {
    try std.testing.expectEqual(16, try solveTwo(std.testing.allocator, sample2));
}

test "real input" {
    try std.testing.expectEqual(7902, try solveOne(std.testing.allocator, input));
    try std.testing.expectEqual(1928, try solveTwo(std.testing.allocator, input));
}
