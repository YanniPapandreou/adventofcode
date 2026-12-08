const std = @import("std");
const problem_input = @embedFile("./data/day_4_input.txt");

const Color = enum {
    red,
    orange,
    yellow,
    green,
    blue,
    violet,
};

const Barcode = std.ArrayList(?Color);

const Candidate = std.ArrayList(Color);

fn parse_barcode_str(alloc: std.mem.Allocator, input: []const u8) !Barcode {
    var barcode: Barcode = .empty;
    for (input) |c| {
        switch (c) {
            'r' => try barcode.append(alloc, .red),
            'o' => try barcode.append(alloc, .orange),
            'y' => try barcode.append(alloc, .yellow),
            'g' => try barcode.append(alloc, .green),
            'b' => try barcode.append(alloc, .blue),
            'v' => try barcode.append(alloc, .violet),
            '?' => try barcode.append(alloc, null),
            else => return error.InvalidBarcode,
        }
    }
    return barcode;
}

test "can parse barcode string" {
    var barcode = try parse_barcode_str(std.testing.allocator, "?rv");
    defer barcode.deinit(std.testing.allocator);
    try std.testing.expectEqual(3, barcode.items.len);
    try std.testing.expectEqualSlices(?Color, &[_]?Color{ null, .red, .violet }, barcode.items);
}

fn get_barcodes(alloc: std.mem.Allocator, input: []const u8) !std.ArrayList(Barcode) {
    var barcodes: std.ArrayList(Barcode) = .empty;
    errdefer barcodes.deinit(alloc);
    var it = std.mem.tokenizeScalar(u8, input, '\n');
    while (it.next()) |line| {
        var barcode = try parse_barcode_str(alloc, line);
        errdefer barcode.deinit(alloc);
        try barcodes.append(alloc, barcode);
    }
    return barcodes;
}

test "can parse barcodes" {
    var barcodes = try get_barcodes(std.testing.allocator, "rgbr\n?rv");
    defer {
        for (barcodes.items) |*barcode| barcode.deinit(std.testing.allocator);
        barcodes.deinit(std.testing.allocator);
    }
    try std.testing.expectEqual(2, barcodes.items.len);
    try std.testing.expectEqualSlices(?Color, &[_]?Color{ .red, .green, .blue, .red }, barcodes.items[0].items);
    try std.testing.expectEqualSlices(?Color, &[_]?Color{ null, .red, .violet }, barcodes.items[1].items);
}

fn can_extend_pattern(barcode: Barcode, partial_pattern: Candidate, pattern_len: usize) bool {
    const pattern_len_so_far = partial_pattern.items.len;
    for (barcode.items, 0..) |entry, i| {
        const pos_in_pattern = i % pattern_len;
        if (pos_in_pattern < pattern_len_so_far) {
            if (entry) |target| {
                const pattern = partial_pattern.items[pos_in_pattern % partial_pattern.items.len]);
                if (target != pattern) {
                    return false;
                }
            }
        }
    }
    return true;
}

pub fn main(init: std.process.Init) !void {
    _ = init;
    std.debug.print("Hello advent of code day 4\n", .{});
}
