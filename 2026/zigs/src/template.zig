const std = @import("std");
const print = std.debug.print;

const input = @embedFile("inputs/dayNN.txt");
const sample1 = @embedFile("inputs/sampleNN-1.txt");
const sample2 = @embedFile("inputs/sampleNN-2.txt");

pub fn main(init: std.process.Init) !void {
    _ = init;
}

test "sample part one" {
    try std.testing.expect(sample1.len >= 0);
}

test "sample part two" {
    try std.testing.expect(sample2.len >= 0);
}
