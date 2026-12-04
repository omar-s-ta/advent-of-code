const std = @import("std");
const print = std.debug.print;

const input = @embedFile("inputs/day03.txt");
const samples1 = [_][]const u8{
    @embedFile("inputs/sample03-1-1.txt"),
    @embedFile("inputs/sample03-1-2.txt"),
    @embedFile("inputs/sample03-1-3.txt"),
    @embedFile("inputs/sample03-1-4.txt"),
};
const samples2 = [_][]const u8{
    @embedFile("inputs/sample03-2-1.txt"),
    @embedFile("inputs/sample03-2-2.txt"),
    @embedFile("inputs/sample03-2-3.txt"),
    @embedFile("inputs/sample03-2-4.txt"),
};
const sample5 = @embedFile("inputs/sample03-5.txt");
const sample5r = @embedFile("inputs/sample03r-5.txt");
const sample30 = @embedFile("inputs/sample03-30.txt");
const samples1r = [_][]const u8{
    @embedFile("inputs/sample03r-1-1.txt"),
    @embedFile("inputs/sample03r-1-2.txt"),
    @embedFile("inputs/sample03r-1-3.txt"),
    @embedFile("inputs/sample03r-1-4.txt"),
};
const samples6r = [_][]const u8{
    @embedFile("inputs/sample03r-6-1.txt"),
    @embedFile("inputs/sample03r-6-2.txt"),
};
const sample196r = @embedFile("inputs/sample03r-196.txt");

const Point = struct { usize, usize };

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

    pub fn countSquares(self: *const Forest, allocator: std.mem.Allocator) !usize {
        const trees = try self.getTrees(allocator);
        defer allocator.free(trees);

        var count: usize = 0;
        for (trees) |tree| {
            for (1..self.rows) |size| {
                if (self.isSquare(tree[0], tree[1], size)) {
                    count += 1;
                }
            }
        }
        return count;
    }

    pub fn countRotatedSquares(self: *const Forest, allocator: std.mem.Allocator) !usize {
        const trees = try self.getTrees(allocator);
        defer allocator.free(trees);

        var count: usize = 0;
        for (trees) |tree| {
            for (0..self.rows) |rSize| {
                for (1..self.cols) |cSize| {
                    if (self.isRotatedSquare(tree[0], tree[1], rSize, cSize)) {
                        count += 1;
                    }
                }
            }
        }
        return count;
    }

    fn getTrees(self: *const Forest, allocator: std.mem.Allocator) ![]Point {
        var list: std.ArrayList(Point) = try .initCapacity(allocator, self.rows * self.cols);
        errdefer list.deinit(allocator);

        for (0..self.rows) |i| {
            for (0..self.cols) |j| {
                if (self.isTree(i, j)) {
                    try list.append(allocator, .{ i, j });
                }
            }
        }
        return list.toOwnedSlice(allocator);
    }

    fn get(self: *const Forest, i: usize, j: usize) u8 {
        return self.grid[i * (self.cols + 1) + j];
    }

    fn isSquare(self: *const Forest, i: usize, j: usize, size: usize) bool {
        return self.isTree(i, j) and self.isTree(i + size, j) and self.isTree(i, j + size) and self.isTree(i + size, j + size);
    }

    fn isRotatedSquare(self: *const Forest, i: usize, j: usize, rs: usize, cs: usize) bool {
        if (rs > j) return false;
        return self.isTree(i, j) and self.isTree(i + rs, j + cs) and self.isTree(i + cs, j - rs) and self.isTree(i + cs + rs, j + cs - rs);
    }

    fn isTree(self: *const Forest, i: usize, j: usize) bool {
        return self.isInside(i, j) and self.get(i, j) == '#';
    }

    fn isInside(self: *const Forest, i: usize, j: usize) bool {
        return i < self.rows and j < self.cols;
    }
};

fn solveOne(allocator: std.mem.Allocator, grid: []const u8) !usize {
    return try Forest.init(grid).countSquares(allocator);
}

fn solveTwo(allocator: std.mem.Allocator, grid: []const u8) !usize {
    return try Forest.init(grid).countRotatedSquares(allocator);
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    print("part_one: {}\n", .{try solveOne(gpa, input)});
    print("part_two: {}\n", .{try solveTwo(gpa, input)});
}

test "dimensions" {
    const forest = Forest.init(samples1[0]);
    try std.testing.expectEqual(5, forest.rows);
    try std.testing.expectEqual(5, forest.cols);
}

test "part_one a" {
    const allocator = std.testing.allocator;
    for (samples1) |sample| {
        try std.testing.expectEqual(1, try solveOne(allocator, sample));
    }
}

test "part_one b" {
    const allocator = std.testing.allocator;
    for (samples2) |sample| {
        try std.testing.expectEqual(2, try solveOne(allocator, sample));
    }
}

test "part_one c" {
    try std.testing.expectEqual(5, try solveOne(std.testing.allocator, sample5));
}

test "part_one d" {
    try std.testing.expectEqual(30, try solveOne(std.testing.allocator, sample30));
}

test "part_two a" {
    const allocator = std.testing.allocator;
    for (samples1r) |sample| {
        try std.testing.expectEqual(1, try solveTwo(allocator, sample));
    }
}

test "part_two b" {
    const allocator = std.testing.allocator;
    for (samples6r) |sample| {
        try std.testing.expectEqual(6, try solveTwo(allocator, sample));
    }
}

test "part_two c" {
    try std.testing.expectEqual(5, try solveTwo(std.testing.allocator, sample5r));
}

test "part_two d" {
    try std.testing.expectEqual(196, try solveTwo(std.testing.allocator, sample196r));
}
