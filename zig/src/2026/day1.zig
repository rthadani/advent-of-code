const std = @import("std");
const Allocator = std.mem.Allocator;

const Entry = struct { value: i64, count: usize };

fn ranksBefore(_: void, a: Entry, b: Entry) bool {
    if (a.count != b.count) return a.count > b.count;
    return a.value < b.value;
}

fn ranksAfter(_: void, a: Entry, b: Entry) bool {
    if (a.count != b.count) return a.count < b.count;
    return a.value < b.value;
}

fn makeCounts(gpa: Allocator, text: []const u8) !std.ArrayList(Entry) {
    var counts: std.AutoHashMapUnmanaged(i64, usize) = .empty;
    defer (counts.deinit(gpa));
    var tokens = std.mem.tokenizeScalar(u8, text, '\n');
    while (tokens.next()) |tok| {
        const n = try std.fmt.parseInt(i64, tok, 10);
        const slot = try counts.getOrPut(gpa, n);
        if (!slot.found_existing) slot.value_ptr.* = 0;
        slot.value_ptr.* += 1;
    }

    var entries: std.ArrayList(Entry) = .empty;
    errdefer entries.deinit(gpa);
    var it = counts.iterator();
    while (it.next()) |kv| {
        try entries.append(gpa, .{ .value = kv.key_ptr.*, .count = kv.value_ptr.* });
    }
    return entries;
}

fn product(entries: []const Entry) i64 {
    var p: i64 = 1;
    for (entries[0..@min(3, entries.len)]) |entry| {
        p *= entry.value;
    }
    return p;
}

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const gpa = init.gpa;

    const text = try std.Io.Dir.cwd().readFileAlloc(io, "../../data/2026/day01.txt", gpa, .limited(64 * 1024 * 1024));
    defer (gpa.free(text));

    var entries = try makeCounts(gpa, text);
    defer entries.deinit(gpa);

    //part 1
    std.mem.sort(Entry, entries.items, {}, ranksBefore);
    std.debug.print("part 1 {d} \n", .{product(entries.items)});

    //part 2
    std.mem.sort(Entry, entries.items, {}, ranksAfter);
    std.debug.print("part 2 {d} \n", .{product(entries.items)});
}
