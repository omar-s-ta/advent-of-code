const std = @import("std");
const aoc = @import("aoc");
const print = std.debug.print;

const input = aoc.resource("year2026/day03.txt");
const samples1 = [_][]const u8{
    aoc.resource("year2026/sample03-1-1.txt"),
    aoc.resource("year2026/sample03-1-2.txt"),
    aoc.resource("year2026/sample03-1-3.txt"),
    aoc.resource("year2026/sample03-1-4.txt"),
};
const samples2 = [_][]const u8{
    aoc.resource("year2026/sample03-2-1.txt"),
    aoc.resource("year2026/sample03-2-2.txt"),
    aoc.resource("year2026/sample03-2-3.txt"),
    aoc.resource("year2026/sample03-2-4.txt"),
};
const sample5 = aoc.resource("year2026/sample03-5.txt");
const sample5r = aoc.resource("year2026/sample03r-5.txt");
const sample30 = aoc.resource("year2026/sample03-30.txt");
const samples1r = [_][]const u8{
    aoc.resource("year2026/sample03r-1-1.txt"),
    aoc.resource("year2026/sample03r-1-2.txt"),
    aoc.resource("year2026/sample03r-1-3.txt"),
    aoc.resource("year2026/sample03r-1-4.txt"),
};
const samples6r = [_][]const u8{
    aoc.resource("year2026/sample03r-6-1.txt"),
    aoc.resource("year2026/sample03r-6-2.txt"),
};
const sample196r = aoc.resource("year2026/sample03r-196.txt");

const Forest = struct {
    rows: usize,
    cols: usize,
    grid: []const u8,

    pub fn init(grid: []const u8) Forest {
        const trimmed = std.mem.trimEnd(u8, grid, "\n");
        const cols = std.mem.findScalar(u8, trimmed, '\n') orelse trimmed.len;
        const rows = std.mem.count(u8, trimmed, "\n") + 1;
        return Forest{ .rows = rows, .cols = cols, .grid = grid };
    }

    pub fn countSquares(self: *const Forest, rotated: bool) usize {
        var count: usize = 0;
        for (0..self.rows) |i| {
            for (0..self.cols) |j| {
                if (self.get(i, j) != '#') {
                    continue;
                }
                const max_rs = if (rotated) j else 0;
                for (0..max_rs + 1) |rc| {
                    if (i + rc >= self.rows) {
                        break;
                    }
                    const max_cs = @min(self.rows - i - rc, self.cols - j);
                    for (1..max_cs) |cs| {
                        if (self.isSquare(i, j, rc, cs)) {
                            count += 1;
                        }
                    }
                }
            }
        }
        return count;
    }

    pub fn countSquaresPairs(self: *const Forest, allocator: std.mem.Allocator, rotated: bool) !usize {
        var trees: std.ArrayList([2]usize) = .empty;
        defer trees.deinit(allocator);
        for (0..self.rows) |i| {
            for (0..self.cols) |j| {
                if (self.get(i, j) == '#') {
                    try trees.append(allocator, .{ i, j });
                }
            }
        }

        var count: usize = 0;
        for (trees.items, 0..) |p, k| {
            const i, const j = p;
            for (trees.items[k + 1 ..]) |q| {
                const qi, const qj = q;
                if (j >= qj) {
                    continue;
                }
                const rs = qi - i;
                const cs = qj - j;
                if (!rotated and rs != 0) {
                    break;
                }
                if (rs > j or i + cs + rs >= self.rows) {
                    continue;
                }
                if (self.get(i + cs, j - rs) == '#' and self.get(i + cs + rs, j + cs - rs) == '#') {
                    count += 1;
                }
            }
        }
        return count;
    }

    fn get(self: *const Forest, i: usize, j: usize) u8 {
        return self.grid[i * (self.cols + 1) + j];
    }

    fn isSquare(self: *const Forest, i: usize, j: usize, rs: usize, cs: usize) bool {
        return self.get(i + rs, j + cs) == '#' and self.get(i + cs, j - rs) == '#' and self.get(i + cs + rs, j + cs - rs) == '#';
    }
};

fn solveOne(grid: []const u8) usize {
    return Forest.init(grid).countSquares(false);
}

fn solveTwo(grid: []const u8) usize {
    return Forest.init(grid).countSquares(true);
}

fn solvePairs(allocator: std.mem.Allocator, grid: []const u8, rotated: bool) !usize {
    return try Forest.init(grid).countSquaresPairs(allocator, rotated);
}

pub fn main() !void {
    print("part_one: {}\n", .{solveOne(input)});
    print("part_two: {}\n", .{solveTwo(input)});
}

test "dimensions" {
    const forest = Forest.init(samples1[0]);
    try std.testing.expectEqual(5, forest.rows);
    try std.testing.expectEqual(5, forest.cols);
}

test "part_one a" {
    for (samples1) |sample| {
        try std.testing.expectEqual(1, solveOne(sample));
        try std.testing.expectEqual(1, try solvePairs(std.testing.allocator, sample, false));
    }
}

test "part_one b" {
    for (samples2) |sample| {
        try std.testing.expectEqual(2, solveOne(sample));
        try std.testing.expectEqual(2, try solvePairs(std.testing.allocator, sample, false));
    }
}

test "part_one c" {
    try std.testing.expectEqual(5, solveOne(sample5));
    try std.testing.expectEqual(5, try solvePairs(std.testing.allocator, sample5, false));
}

test "part_one d" {
    try std.testing.expectEqual(30, solveOne(sample30));
    try std.testing.expectEqual(30, try solvePairs(std.testing.allocator, sample30, false));
}

test "part_two a" {
    for (samples1r) |sample| {
        try std.testing.expectEqual(1, solveTwo(sample));
        try std.testing.expectEqual(1, try solvePairs(std.testing.allocator, sample, true));
    }
}

test "part_two b" {
    for (samples6r) |sample| {
        try std.testing.expectEqual(6, solveTwo(sample));
        try std.testing.expectEqual(6, try solvePairs(std.testing.allocator, sample, true));
    }
}

test "part_two c" {
    try std.testing.expectEqual(5, solveTwo(sample5r));
    try std.testing.expectEqual(5, try solvePairs(std.testing.allocator, sample5r, true));
}

test "part_two d" {
    try std.testing.expectEqual(196, solveTwo(sample196r));
    try std.testing.expectEqual(196, try solvePairs(std.testing.allocator, sample196r, true));
}

test "real input" {
    try std.testing.expectEqual(316, solveOne(input));
    try std.testing.expectEqual(1273, solveTwo(input));
    try std.testing.expectEqual(316, try solvePairs(std.testing.allocator, input, false));
    try std.testing.expectEqual(1273, try solvePairs(std.testing.allocator, input, true));
}
