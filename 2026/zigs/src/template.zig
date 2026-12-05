const std = @import("std");
const print = std.debug.print;

const input = @embedFile("inputs/dayNN.txt");
const sample = @embedFile("inputs/sampleNN.txt");

pub fn main(init: std.process.Init) !void {
    _ = init;
}

test "sample" {
    try std.testing.expect(sample.len >= 0);
}
