const std = @import("std");
const aoc = @import("aoc");
const search = aoc.search;
const print = std.debug.print;
const fmt = std.fmt;
const mem = std.mem;

const input = aoc.resource("year2026/day05.txt");
const sample1 = aoc.resource("year2026/sample05-1.txt");
const sample2 = aoc.resource("year2026/sample05-2.txt");
const LIMIT = 10000;

const Op = union(enum) {
    mul: i32,
    div: i32,
    append: i32,
    oct,
    bksp,
    replace: struct { f: i32, t: i32 },

    fn parse(button: []const u8) !Op {
        return switch (button[0]) {
            'o' => .oct,
            'b' => .bksp,
            '*' => .{ .mul = try fmt.parseInt(i32, button[1..], 10) },
            '/' => .{ .div = try fmt.parseInt(i32, button[1..], 10) },
            '0'...'9' => if (std.mem.findScalar(u8, button, '>')) |_|
                .{ .replace = .{ .f = button[0] - '0', .t = button[button.len - 1] - '0' } }
            else
                .{ .append = try fmt.parseInt(i32, button, 10) },
            else => error.UnknownButton,
        };
    }

    fn apply(self: Op, n: i32) i32 {
        return switch (self) {
            .oct => toOctal(n),
            .bksp => @divTrunc(n, 10),
            .mul => |m| n * m,
            .div => |d| @divTrunc(n, d),
            .append => |a| n * 10 + a,
            .replace => |r| toReplaced(r.f, r.t, n),
        };
    }
};

fn toOctal(n: i32) i32 {
    var rest = n;
    var result: i32 = 0;
    var p: i32 = 1;
    while (rest != 0) {
        result += @rem(rest, 8) * p;
        rest = @divTrunc(rest, 8);
        if (rest != 0) p *= 10;
    }
    return result;
}

fn toReplaced(f: i32, t: i32, n: i32) i32 {
    if (n == 0) return if (f == 0) t else 0;
    var rest = n;
    var result: i32 = 0;
    var p: i32 = 1;
    while (rest != 0) {
        const r = @rem(rest, 10);
        result += (if (r == f) t else r) * p;
        rest = @divTrunc(rest, 10);
        if (rest != 0) p *= 10;
    }
    return result;
}

const Buttons = struct {
    ops: []const Op,

    pub fn neighbours(self: *const Buttons, n: i32, out: *std.ArrayList(i32), allocator: mem.Allocator) !void {
        for (self.ops) |op| {
            const next = op.apply(n);
            if (next < LIMIT) try out.append(allocator, next);
        }
    }
};

fn solve(allocator: mem.Allocator, text: []const u8, maxDepth: ?u32) !i32 {
    const command = mem.trimEnd(u8, text, "\n");
    const count = mem.count(u8, command, " ") + 1;
    var splits = mem.tokenizeScalar(u8, command, ' ');

    const ops = try allocator.alloc(Op, count);
    defer allocator.free(ops);

    var i: usize = 0;
    while (splits.next()) |button| {
        ops[i] = try Op.parse(mem.trim(u8, button, "[]"));
        i += 1;
    }

    var map = try search.bfs(i32, allocator, 0, maxDepth, &Buttons{ .ops = ops });
    defer map.deinit();

    var result: i32 = 0;
    var it = map.keyIterator();
    while (it.next()) |key| result += key.*;
    return result;
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    print("part one: {}\n", .{try solve(gpa, input, 3)});
    print("part two: {}\n", .{try solve(gpa, input, null)});
}

test "sample part one" {
    try std.testing.expectEqual(4268, try solve(std.testing.allocator, sample1, 3));
}

test "sample part two" {
    try std.testing.expectEqual(35332647, try solve(std.testing.allocator, sample2, null));
}

test "real input" {
    try std.testing.expectEqual(18957, try solve(std.testing.allocator, input, 3));
    try std.testing.expectEqual(40767683, try solve(std.testing.allocator, input, null));
}
