const std = @import("std");
const problem_input = @embedFile("./data/day_2_input.txt");

fn char_to_value(char: u8) ?usize {
    switch (char) {
        'o' => return 0,
        'y' => return 1,
        'g' => return 2,
        'b' => return 3,
        'v' => return 4,
        'r' => return 5,
        else => return null,
    }
}

fn parse_program(alloc: std.mem.Allocator, program: []const u8) !std.ArrayList(usize) {
    var vals: std.ArrayList(usize) = .empty;
    for (program) |char| {
        if (char_to_value(char)) |val| {
            try vals.append(alloc, val);
        }
    }
    return vals;
}

fn total_distance(program: std.ArrayList(usize)) !usize {
    var pos: usize = 0;
    var current: usize = 5;
    for (program.items) |target| {
        pos += (5 + target - current) % 6 + 1;
        current = target;
    }
    return pos;
}

test "part 1 examples pass" {
    var program1 = try parse_program(std.testing.allocator, "obbvb");
    defer program1.deinit(std.testing.allocator);
    try std.testing.expectEqual(try total_distance(program1), 16);

    var program2 = try parse_program(std.testing.allocator, "roygbv");
    defer program2.deinit(std.testing.allocator);
    try std.testing.expectEqual(try total_distance(program2), 11);

    var program3 = try parse_program(std.testing.allocator, "vbgyor");
    defer program3.deinit(std.testing.allocator);
    try std.testing.expectEqual(try total_distance(program3), 30);

    var program4 = try parse_program(std.testing.allocator, "vvvvvv");
    defer program4.deinit(std.testing.allocator);
    try std.testing.expectEqual(try total_distance(program4), 35);
}

fn part1(alloc: std.mem.Allocator, input: []const u8) !usize {
    var program = try parse_program(alloc, input);
    defer program.deinit(alloc);
    return try total_distance(program);
}

fn part2(alloc: std.mem.Allocator, input: []const u8) !usize {
    var program = try parse_program(alloc, input);
    defer program.deinit(alloc);
    std.mem.sort(usize, program.items, {}, comptime std.sort.desc(usize));
    return try total_distance(program);
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const ans1 = try part1(gpa, problem_input);
    std.debug.print("Answer for part 1 is: {d}\n", .{ans1});
    const ans2 = try part2(gpa, problem_input);
    std.debug.print("Answer for part 2 is: {d}\n", .{ans2});
}
