const std = @import("std");
const problem_input = @embedFile("data/day_8_input.txt");
// const example_input = @embedFile("data/day_8_example.txt");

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
            .start = start - 1,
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

    pub fn generate_password(self: *PassInfo) ![]const u8 {
        const end: usize = self.start + self.len;
        var n: usize = 1;
        while (self.seed.items.len < end) : (n += 1) {
            const tmp = try self.allocator.dupe(u8, self.seed.items[(n - 1)..(2 * n - 1)]);
            defer self.allocator.free(tmp);
            std.mem.reverse(u8, tmp);
            try self.seed.appendSlice(self.allocator, tmp);
        }
        return self.seed.items[self.start..end];
    }
};

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    var pass_info = try PassInfo.parse(gpa, problem_input);
    defer pass_info.deinit();
    const password = try pass_info.generate_password();
    std.debug.print("password: {s}\n", .{password});
}
