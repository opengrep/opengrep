//! Container doc comment.
const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;

/// Doc comment.
pub const Error = error{ NotFound, Invalid } || Allocator.Error;

pub const max_items: usize = 1 << 10;
var counter: u32 align(8) = 0;
threadlocal var scratch: [64]u8 = undefined;
export const version: c_int = 1;
extern "c" fn printf(format: [*:0]const u8, ...) c_int;

const Color = enum(u8) {
    red = 1,
    green,
    blue,
    _,

    pub fn isWarm(self: Color) bool {
        return self == .red;
    }
};

const Value = union(enum) {
    int: i64,
    float: f64,
    none,
};

const Header = packed struct(u32) {
    kind: u4,
    flags: u12 = 0,
    length: u16,
};

const Vec = extern struct {
    x: f32 align(4),
    y: f32,
};

const Opaque = opaque {};

pub fn List(comptime T: type) type {
    return struct {
        const Self = @This();

        items: []T = &.{},
        capacity: usize = 0,

        pub fn deinit(self: *Self, gpa: Allocator) void {
            gpa.free(self.items.ptr[0..self.capacity]);
            self.* = undefined;
        }

        pub inline fn len(self: *const Self) usize {
            return self.items.len;
        }
    };
}

fn callback(comptime f: fn (u8) anyerror!void, args: anytype) callconv(.c) void {
    _ = f;
    _ = args;
}

fn pointers(a: *u8, b: [*]const u8, c: [*c]u8, d: ?*volatile u32, e: *allowzero align(1) u8) void {
    _ = .{ a, b, c, d, e };
}

test "list" {
    var list: List(u8) = .{};
    defer list.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 0), list.len());
}

test Color {
    try std.testing.expect(Color.red.isWarm());
}

comptime {
    std.debug.assert(@sizeOf(Header) == 4);
}
