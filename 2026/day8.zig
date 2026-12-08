const std = @import("std");
const problem_input = @embedFile("data/day_8_input.txt");
const example_input = @embedFile("data/day_8_example.txt");

const PassInfo = struct {
    seed: std.ArrayList(u8),
    start: usize,
    len: usize,
    allocator: std.mem.Allocator,

    pub fn init(alloc: std.mem.Allocator, seed: []const u8, start: usize, len: usize) !PassInfo {
        var list: std.ArrayList(u8) = .empty;
        try list.appendSlice(alloc, seed);
        return .{
            .seed = list,
            .start = start,
            .len = len,
            .allocator = alloc,
        };
    }

    pub fn deinit(self: *PassInfo) void {
        self.seed.deinit(self.allocator);
        self.* = undefined;
    }

    pub fn parse(alloc: std.mem.Allocator, input: []const u8) !PassInfo {
        var it = std.mem.tokenizeScalar(u8, input, '\n');
        const seed_line = it.next() orelse return error.InvalidInput;
        const seed = std.mem.cutPrefix(u8, seed_line, "Seed: ") orelse return error.InvalidSeedLine;
        const start_line = it.next() orelse return error.InvalidInput;
        const start_str = std.mem.cutPrefix(u8, start_line, "Password start: ") orelse return error.InvalidStartLine;
        const start = try std.fmt.parseInt(usize, start_str, 10);
        const len_line = it.next() orelse return error.InvalidInput;
        const len_str = std.mem.cutPrefix(u8, len_line, "Password length: ") orelse return error.InvalidlenLine;
        const len = try std.fmt.parseInt(usize, len_str, 10);
        return PassInfo.init(alloc, seed, start, len);
    }
};

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    std.debug.print("hello from advent of code day 8.\n", .{});
    var pass_info = try PassInfo.parse(gpa, example_input);
    defer pass_info.deinit();
    std.debug.print("pass_info: {any}\n", .{pass_info});
}
