const std = @import("std");
const input = @embedFile("inputs/day01.txt");

pub fn main() void {
    std.debug.print("{}", .{input.len});
}
