const std = @import("std");

/// Hash map context that hashes and compares by *content*, following
/// slices and pointers.
/// Works for ints, enums, strings (`[]const u8`), arrays, tuples,
/// and structs that contain any of these.
pub fn DeepContext(comptime K: type) type {
    return struct {
        pub fn hash(_: @This(), key: K) u64 {
            if (comptime canCompareAsBytes(K)) return std.hash.Wyhash.hash(0, std.mem.asBytes(&key));
            var hasher = std.hash.Wyhash.init(0);
            std.hash.autoHashStrat(&hasher, key, .DeepRecursive);
            return hasher.final();
        }

        pub fn eql(_: @This(), a: K, b: K) bool {
            if (comptime canCompareAsBytes(K)) return std.mem.eql(u8, std.mem.asBytes(&a), std.mem.asBytes(&b));
            return deepEql(a, b);
        }
    };
}

/// True if K's bytes fully determine its value: no padding, no unused bits, no pointers.
fn canCompareAsBytes(comptime K: type) bool {
    if (!std.meta.hasUniqueRepresentation(K)) return false;
    return switch (@typeInfo(K)) {
        .pointer, .optional => false,
        .array => |info| canCompareAsBytes(info.child),
        .@"struct" => |info| {
            inline for (info.field_types) |F| if (!canCompareAsBytes(F)) return false;
            return true;
        },
        else => true,
    };
}

fn deepEql(a: anytype, b: @TypeOf(a)) bool {
    const T = @TypeOf(a);
    switch (@typeInfo(T)) {
        .pointer => |p| switch (p.size) {
            .slice => {
                if (a.len != b.len) return false;
                if (comptime @typeInfo(p.child) == .int) return std.mem.eql(p.child, a, b);
                for (a, b) |x, y| if (!deepEql(x, y)) return false;
                return true;
            },
            .one => return deepEql(a.*, b.*),
            else => @compileError("deepEql: unsupported pointer type " ++ @typeName(T)),
        },
        .array => {
            for (a, b) |x, y| if (!deepEql(x, y)) return false;
            return true;
        },
        .@"struct" => |info| {
            if (info.layout == .@"packed") return a == b;
            inline for (info.field_names) |name| {
                if (!deepEql(@field(a, name), @field(b, name))) return false;
            }
            return true;
        },
        .optional => {
            if (a) |x| {
                if (b) |y| return deepEql(x, y);
                return false;
            }
            return b == null;
        },
        .@"union" => |info| {
            const Tag = info.tag_type orelse @compileError("deepEql: untagged union " ++ @typeName(T));
            if (@as(Tag, a) != @as(Tag, b)) return false;
            return switch (a) {
                inline else => |val, tag| deepEql(val, @field(b, @tagName(tag))),
            };
        },
        else => return a == b,
    }
}

/// State -> depth at which it was first reached
pub fn Distances(comptime S: type) type {
    return std.HashMap(S, u32, DeepContext(S), std.hash_map.default_max_load_percentage);
}

pub fn bfs(comptime S: type, allocator: std.mem.Allocator, init: S, max_depth: ?u32, ctx: anytype) !Distances(S) {
    return bfsFrom(S, allocator, &.{init}, max_depth, ctx);
}

/// Breadth-first search from several start states (all at depth 0).
///
/// `ctx` must provide:
///     fn neighbours(ctx, state: S, out: *std.ArrayList(S), allocator: std.mem.Allocator) !void
/// Append neighbours to `out` using `allocator`. `out` is cleared before each call.
///
/// `maxDepth = null` means no limit.
///
/// Ownership: the map stores states as-is and does not copy them. If states
/// point to memory (e.g. strings), that memory must outlive the map. The simplest
/// approach is to allocate states from an arena that is freed after the map.
/// Caller must `deinit` the returned map.
pub fn bfsFrom(comptime S: type, allocator: std.mem.Allocator, inits: []const S, max_depth: ?u32, ctx: anytype) !Distances(S) {
    const Item = struct { S, u32 };
    const limit = max_depth orelse std.math.maxInt(u32);

    var distances: Distances(S) = .init(allocator);
    errdefer distances.deinit();

    var queue: std.Deque(Item) = .empty;
    defer queue.deinit(allocator);

    var neighbours: std.ArrayList(S) = .empty;
    defer neighbours.deinit(allocator);

    for (inits) |state| {
        if (try visit(S, &distances, state, 0) and 0 < limit)
            try queue.pushBack(allocator, .{ state, 0 });
    }

    while (queue.popFront()) |item| {
        const state, const depth = item;
        neighbours.clearRetainingCapacity();
        try ctx.neighbours(state, &neighbours, allocator);
        for (neighbours.items) |next| {
            if (try visit(S, &distances, next, depth + 1) and depth + 1 < limit)
                try queue.pushBack(allocator, .{ next, depth + 1 });
        }
    }
    return distances;
}

/// Records `state` at `depth` if unseen. Returns true if it was new.
fn visit(comptime S: type, distances: *Distances(S), state: S, depth: u32) !bool {
    const entry = try distances.getOrPut(state);
    if (entry.found_existing) return false;
    entry.value_ptr.* = depth;
    return true;
}

test "int states" {
    const Ctx = struct {
        pub fn neighbours(_: @This(), n: i32, out: *std.ArrayList(i32), allocator: std.mem.Allocator) !void {
            if (n < 10) try out.append(allocator, n + 1);
            if (n < 10) try out.append(allocator, n * 2);
        }
    };
    var d = try bfs(i32, std.testing.allocator, 1, null, Ctx{});
    defer d.deinit();

    try std.testing.expectEqual(0, d.get(1).?);
    try std.testing.expectEqual(3, d.get(8).?); // 1 -> 2 -> 4 -> 8
    try std.testing.expectEqual(null, d.get(100));
}

test "string states" {
    // Appends 'a' or 'b' until length 3. Strings are allocated from an arena
    // that outlives the map.
    const Ctx = struct {
        arena: std.mem.Allocator,

        pub fn neighbours(self: @This(), s: []const u8, out: *std.ArrayList([]const u8), allocator: std.mem.Allocator) !void {
            if (s.len >= 3) return;
            for ("ab") |c| {
                const next = try std.mem.concat(self.arena, u8, &.{ s, &.{c} });
                try out.append(allocator, next);
            }
        }
    };
    var arena: std.heap.ArenaAllocator = .init(std.testing.allocator);
    defer arena.deinit();

    var d = try bfs([]const u8, std.testing.allocator, "", null, Ctx{ .arena = arena.allocator() });
    defer d.deinit();

    try std.testing.expectEqual(15, d.count()); // 1 + 2 + 4 + 8
    try std.testing.expectEqual(2, d.get("ab").?); // lookup by content, not pointer
}

test "deepEql: slice of structs" {
    const P = struct { x: i32, y: i32 };
    const C = DeepContext([]const P);
    const a: []const P = &.{ .{ .x = 1, .y = 2 }, .{ .x = 3, .y = 4 } };
    const b: []const P = &.{ .{ .x = 1, .y = 2 }, .{ .x = 3, .y = 4 } };
    const c: []const P = &.{ .{ .x = 1, .y = 2 }, .{ .x = 3, .y = 5 } };
    try std.testing.expect(C.eql(.{}, a, b));
    try std.testing.expect(!C.eql(.{}, a, c));
    try std.testing.expectEqual(C.hash(.{}, a), C.hash(.{}, b));
}

test "deepEql: slice of pointers compares contents" {
    const x: i32 = 5;
    const y: i32 = 5;
    const z: i32 = 6;
    const C = DeepContext([]const *const i32);
    const a: []const *const i32 = &.{&x};
    const b: []const *const i32 = &.{&y};
    const c: []const *const i32 = &.{&z};
    try std.testing.expect(C.eql(.{}, a, b));
    try std.testing.expect(!C.eql(.{}, a, c));
    try std.testing.expectEqual(C.hash(.{}, a), C.hash(.{}, b));
}

test "struct with slice, maxDepth" {
    const S = struct { pos: [2]i32, tag: []const u8 };
    const Ctx = struct {
        pub fn neighbours(_: @This(), s: S, out: *std.ArrayList(S), allocator: std.mem.Allocator) !void {
            try out.append(allocator, .{ .pos = .{ s.pos[0] + 1, s.pos[1] }, .tag = s.tag });
            try out.append(allocator, .{ .pos = .{ s.pos[0], s.pos[1] + 1 }, .tag = s.tag });
        }
    };
    var d = try bfs(S, std.testing.allocator, .{ .pos = .{ 0, 0 }, .tag = "x" }, 2, Ctx{});
    defer d.deinit();

    try std.testing.expectEqual(6, d.count()); // 1 + 2 + 3 grid points within distance 2
    try std.testing.expectEqual(2, d.get(.{ .pos = .{ 1, 1 }, .tag = "x" }).?);
}
