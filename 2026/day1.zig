const std = @import("std");
const problem_input = @embedFile("./data/day_1_input.txt");
const example_input = @embedFile("./data/day_1_example.txt");

const Entry = struct { key: u32, count: usize };

fn get_counts(alloc: std.mem.Allocator, input: []const u8) !std.AutoHashMap(u32, usize) {
    var counts: std.AutoHashMap(u32, usize) = .init(alloc);
    var it = std.mem.tokenizeScalar(u8, input, '\n');
    while (it.next()) |line| {
        const num: u32 = try std.fmt.parseInt(u32, line, 10);
        const entry = try counts.getOrPut(num);
        if (!entry.found_existing) entry.value_ptr.* = 0;
        entry.value_ptr.* += 1;
    }
    return counts;
}

fn topN(alloc: std.mem.Allocator, counts: std.AutoHashMap(u32, usize), n: usize) ![]Entry {
    const entries = try alloc.alloc(Entry, counts.count());
    defer alloc.free(entries);

    var i: usize = 0;
    var it = counts.iterator();
    while (it.next()) |kv| : (i += 1) {
        entries[i] = .{ .key = kv.key_ptr.*, .count = kv.value_ptr.* };
    }

    // Sort descending by count.
    std.mem.sort(Entry, entries, {}, struct {
        fn lessThan(_: void, a: Entry, b: Entry) bool {
            return a.count > b.count;
        }
    }.lessThan);

    // Return the top n. Note: the slice returned here is a view into `entries`,
    // so this version copies into a new allocation before freeing.
    const top = try alloc.dupe(Entry, entries[0..@min(n, entries.len)]);
    return top;
}

fn bottomN(alloc: std.mem.Allocator, counts: std.AutoHashMap(u32, usize), n: usize) ![]Entry {
    const entries = try alloc.alloc(Entry, counts.count());
    defer alloc.free(entries);

    var i: usize = 0;
    var it = counts.iterator();
    while (it.next()) |kv| : (i += 1) {
        entries[i] = .{ .key = kv.key_ptr.*, .count = kv.value_ptr.* };
    }

    // Sort ascending by count.
    std.mem.sort(Entry, entries, {}, struct {
        fn lessThan(_: void, a: Entry, b: Entry) bool {
            return a.count < b.count;
        }
    }.lessThan);

    // Return the bottom n. Note: the slice returned here is a view into `entries`,
    // so this version copies into a new allocation before freeing.
    const bottom = try alloc.dupe(Entry, entries[0..@min(n, entries.len)]);
    return bottom;
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;
    var counts = try get_counts(gpa, problem_input);
    defer counts.deinit();
    const top3 = try topN(gpa, counts, 3);
    defer gpa.free(top3);
    var ans1: u32 = 1;
    for (top3) |e| ans1 *= e.key;
    std.debug.print("Answer for part 1 is: {d}\n", .{ans1});
    const bottom3 = try bottomN(gpa, counts, 3);
    defer gpa.free(bottom3);
    var ans2: u32 = 1;
    for (bottom3) |e| ans2 *= e.key;
    std.debug.print("Answer for part 2 is: {d}\n", .{ans2});
}
