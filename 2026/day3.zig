const std = @import("std");
const problem_input = @embedFile("./data/day_3_input.txt");

const Cell = enum {
    tree,
    ground,
};

const Row = std.ArrayList(Cell);
const Grid = std.ArrayList(Row);
const Point = struct {
    x: usize,
    y: usize,
};

fn parse_row(alloc: std.mem.Allocator, input: []const u8) !Row {
    var row: Row = .empty;
    for (input) |char| {
        switch (char) {
            '.' => try row.append(alloc, .ground),
            '#' => try row.append(alloc, .tree),
            else => continue,
        }
    }
    return row;
}

fn parse_grid(alloc: std.mem.Allocator, input: []const u8) !Grid {
    var grid: Grid = .empty;
    var it = std.mem.tokenizeScalar(u8, input, '\n');
    while (it.next()) |line| {
        const row = try parse_row(alloc, line);
        try grid.append(alloc, row);
    }
    return grid;
}

test "can parse grid" {
    var grid = try parse_grid(std.testing.allocator, "#..\n.##");
    defer {
        for (grid.items) |*row| row.deinit(std.testing.allocator);
        grid.deinit(std.testing.allocator);
    }
    try std.testing.expectEqual(2, grid.items.len);
    try std.testing.expectEqualSlices(Cell, &[_]Cell{ .tree, .ground, .ground }, grid.items[0].items);
    try std.testing.expectEqualSlices(Cell, &[_]Cell{ .ground, .tree, .tree }, grid.items[1].items);
}

fn corners_form_square(grid: Grid, point: Point, delta: usize) !bool {
    const corner_coords = [_]Point{
        .{ .x = point.x, .y = point.y },
        .{ .x = point.x + delta, .y = point.y },
        .{ .x = point.x, .y = point.y + delta },
        .{ .x = point.x + delta, .y = point.y + delta },
    };
    for (corner_coords) |corner_coord| {
        if (corner_coord.y >= grid.items.len) {
            return error.RowOutOfBounds;
        }
        const row = grid.items[corner_coord.y];
        if (corner_coord.x >= row.items.len) {
            return error.ColOutOfBounds;
        }
        switch (row.items[corner_coord.x]) {
            .ground => return false,
            .tree => continue,
        }
    }
    return true;
}

test "corners_form_square can detect square" {
    var grid = try parse_grid(std.testing.allocator, "#...#\n.##..\n.##..\n.....\n#...#");
    defer {
        for (grid.items) |*row| row.deinit(std.testing.allocator);
        grid.deinit(std.testing.allocator);
    }
    try std.testing.expect(try corners_form_square(grid, .{ .x = 1, .y = 1 }, 1));
}

test "corners_form_square can detect non-squares" {
    var grid = try parse_grid(std.testing.allocator, "#...#\n.##..\n.#...\n.....\n#...#");
    defer {
        for (grid.items) |*row| row.deinit(std.testing.allocator);
        grid.deinit(std.testing.allocator);
    }
    try std.testing.expect(!(try corners_form_square(grid, .{ .x = 1, .y = 1 }, 1)));
}

fn part1(alloc: std.mem.Allocator, input: []const u8) !usize {
    var grid = try parse_grid(alloc, input);
    defer {
        for (grid.items) |*row| row.deinit(alloc);
        grid.deinit(alloc);
    }
    const n_rows = grid.items.len;
    const n_cols = grid.items[0].items.len;
    var count: usize = 0;
    for (grid.items, 0..) |row, y| {
        for (row.items, 0..) |_, x| {
            const delta_max = @min(n_cols - x, n_rows - y);
            for (1..delta_max) |delta| {
                if (try corners_form_square(grid, .{ .x = x, .y = y }, delta)) {
                    count += 1;
                }
            }
        }
    }
    return count;
}

fn corners_form_rotated_square(grid: Grid, point: Point, dx: usize, dy: usize) !bool {
    const x: isize = @intCast(point.x);
    const y: isize = @intCast(point.y);
    const ix: isize = @intCast(dx);
    const iy: isize = @intCast(dy);
    const candidates = [_][2]isize{
        .{ x, y },
        .{ x + ix, y + iy },
        .{ x + ix - iy, y + iy + ix },
        .{ x - iy, y + ix },
    };
    for (candidates) |c| {
        // Corners off the top or left edge are not trees, matching the Roc version.
        if (c[0] < 0 or c[1] < 0) return false;
        const corner_coord = Point{ .x = @intCast(c[0]), .y = @intCast(c[1]) };
        if (corner_coord.y >= grid.items.len) return false;
        const row = grid.items[corner_coord.y];
        if (corner_coord.x >= row.items.len) return false;
        switch (row.items[corner_coord.x]) {
            .ground => return false,
            .tree => continue,
        }
    }
    return true;
}

test "corners_form_rotated_square can detect square" {
    const test_input =
        \\.#...
        \\....#
        \\.....
        \\#....
        \\...#.
    ;
    var grid = try parse_grid(std.testing.allocator, test_input);
    defer {
        for (grid.items) |*row| row.deinit(std.testing.allocator);
        grid.deinit(std.testing.allocator);
    }
    try std.testing.expect(try corners_form_rotated_square(grid, .{ .x = 1, .y = 0 }, 3, 1));
}

fn part2(alloc: std.mem.Allocator, input: []const u8) !usize {
    var grid = try parse_grid(alloc, input);
    defer {
        for (grid.items) |*row| row.deinit(alloc);
        grid.deinit(alloc);
    }
    const n_rows = grid.items.len;
    const n_cols = grid.items[0].items.len;
    var count: usize = 0;
    for (grid.items, 0..) |row, y| {
        for (row.items, 0..) |_, x| {
            for (1..n_cols - x + 1) |dx| {
                for (0..n_rows - y + 1) |dy| {
                    if (try corners_form_rotated_square(grid, .{ .x = x, .y = y }, dx, dy)) {
                        count += 1;
                    }
                }
            }
        }
    }
    return count;
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    const ans1 = try part1(gpa, problem_input);
    std.debug.print("Answer for part 1 is: {d}.\n", .{ans1});
    const ans2 = try part2(gpa, problem_input);
    std.debug.print("Answer for part 2 is: {d}.\n", .{ans2});
}
