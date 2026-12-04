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
    }
}

test "part_one b" {
    for (samples2) |sample| {
        try std.testing.expectEqual(2, solveOne(sample));
    }
}

test "part_one c" {
    try std.testing.expectEqual(5, solveOne(sample5));
}

test "part_one d" {
    try std.testing.expectEqual(30, solveOne(sample30));
}

test "part_two a" {
    for (samples1r) |sample| {
        try std.testing.expectEqual(1, solveTwo(sample));
    }
}

test "part_two b" {
    for (samples6r) |sample| {
        try std.testing.expectEqual(6, solveTwo(sample));
    }
}

test "part_two c" {
    try std.testing.expectEqual(5, solveTwo(sample5r));
}

test "part_two d" {
    try std.testing.expectEqual(196, solveTwo(sample196r));
}

test "real input" {
    try std.testing.expectEqual(316, solveOne(input));
    try std.testing.expectEqual(1273, solveTwo(input));
}
