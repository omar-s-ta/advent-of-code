const std = @import("std");
const aoc = @import("aoc");
const print = std.debug.print;

const input = aoc.resource("yearYYYY/dayNN.txt");
const sample1 = aoc.resource("yearYYYY/sampleNN-1.txt");
const sample2 = aoc.resource("yearYYYY/sampleNN-2.txt");

pub fn main(init: std.process.Init) !void {
    _ = init;
}

test "sample part one" {
    try std.testing.expect(sample1.len >= 0);
}

test "sample part two" {
    try std.testing.expect(sample2.len >= 0);
}
