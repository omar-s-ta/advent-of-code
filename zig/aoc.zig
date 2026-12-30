pub const search = @import("src/search.zig");

pub fn resource(comptime path: []const u8) []const u8 {
    return @embedFile("resources/" ++ path);
}

test {
    @import("std").testing.refAllDecls(@This());
}
