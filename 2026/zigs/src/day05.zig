const std = @import("std");
const print = std.debug.print;

const input = @embedFile("inputs/day05.txt");
const sample1 = @embedFile("inputs/sample05-1.txt");
const sample2 = @embedFile("inputs/sample05-2.txt");
const LIMIT = 10000;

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
    buttons: [][]const u8,

    fn apply(self: *const Buttons, allocator: std.mem.Allocator, n: i32) ![]?i32 {
        var out = try allocator.alloc(?i32, self.buttons.len);
        @memset(out, null);
        for (self.buttons, 0..) |button, i| {
            const next = switch (button[0]) {
                'o' => toOctal(n),
                'b' => @divTrunc(n, 10),
                '*' => n * try std.fmt.parseInt(i32, button[1..], 10),
                '/' => @divTrunc(n, try std.fmt.parseInt(i32, button[1..], 10)),
                '0'...'9' => if (std.mem.findScalar(u8, button, '>')) |_|
                    toReplaced(button[0] - '0', button[button.len - 1] - '0', n)
                else
                    n * 10 + try std.fmt.parseInt(i32, button, 10),
                else => n,
            };
            if (next >= LIMIT) continue;
            out[i] = next;
        }
        return out;
    }
};

fn bfs(allocator: std.mem.Allocator, start: i32, maxDepth: i32, buttons: *const Buttons) !std.AutoHashMap(i32, i32) {
    var queue: std.Deque([2]i32) = .empty;
    defer queue.deinit(allocator);

    var distances = std.AutoHashMap(i32, i32).init(allocator);
    errdefer distances.deinit();

    try queue.pushBack(allocator, .{ start, 0 });
    try distances.put(start, 0);

    while (queue.popFront()) |top| {
        const state, const depth = top;
        const nextStates = try buttons.apply(allocator, state);
        defer allocator.free(nextStates);
        for (nextStates) |maybe| {
            if (maybe) |nextState| {
                if (!distances.contains(nextState)) {
                    try distances.put(nextState, depth + 1);
                    if (depth + 1 < maxDepth) try queue.pushBack(allocator, .{ nextState, depth + 1 });
                }
            }
        }
    }
    return distances;
}

fn solve(allocator: std.mem.Allocator, text: []const u8, maxDepth: i32) !i32 {
    const command = std.mem.trimEnd(u8, text, "\n");
    const count = std.mem.count(u8, command, " ") + 1;
    var splits = std.mem.tokenizeScalar(u8, command, ' ');

    const buttons = try allocator.alloc([]const u8, count);
    defer allocator.free(buttons);

    var i: usize = 0;
    while (splits.next()) |button| {
        const trimmed = std.mem.trim(u8, button, "[]");
        buttons[i] = trimmed;
        i += 1;
    }

    var map = try bfs(allocator, 0, maxDepth, &Buttons{ .buttons = buttons });
    defer map.deinit();

    var result: i32 = 0;
    var it = map.keyIterator();
    while (it.next()) |key| {
        result += key.*;
    }
    return result;
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    print("part one: {}\n", .{try solve(gpa, input, 3)});
    print("part two: {}\n", .{try solve(gpa, input, std.math.maxInt(i32))});
}

test "sample part one" {
    try std.testing.expectEqual(4268, try solve(std.testing.allocator, sample1, 3));
}

test "sample part two" {
    try std.testing.expectEqual(35332647, try solve(std.testing.allocator, sample2, std.math.maxInt(i32)));
}

test "real input" {
    try std.testing.expectEqual(18957, try solve(std.testing.allocator, input, 3));
    try std.testing.expectEqual(40767683, try solve(std.testing.allocator, input, std.math.maxInt(i32)));
}
