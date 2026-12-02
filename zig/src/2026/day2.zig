const std = @import("std");
const Allocator = std.mem.Allocator;

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const gpa = init.gpa;

    const raw = try std.Io.Dir.cwd().readFileAlloc(io, "../../data/2026/day02.txt", gpa, .limited(64 * 1024 * 1024));
    defer gpa.free(raw);
    const text = std.mem.trim(u8, raw, &std.ascii.whitespace);

    std.debug.print("part 1 {d}\n", .{try walk(gpa, 'r', text)});

    const sorted = try rearrangeInstr(gpa, text);
    defer gpa.free(sorted);
    std.debug.print("part 2 {d}\n", .{try walk(gpa, 'r', sorted)});
}

fn walk(gpa: Allocator, startAt: u8, instructions: []const u8) !usize {
    const pattern = "roygbv";

    var tape: std.ArrayList(u8) = .empty;
    defer tape.deinit(gpa);

    try tape.appendSlice(gpa, pattern);

    const initPos = std.mem.findScalar(u8, pattern, startAt) orelse return error.InvalidInstruction;
    var pos: usize = initPos;
    var distance: usize = 0;
    for (instructions) |letter| {
        const target = std.mem.findScalar(u8, pattern, letter) orelse return error.InvalidInstruction;
        if (target > pos) {
            distance += target - pos;
        } else {
            distance += pattern.len - pos + target;
        }
        pos = target;
    }
    return distance;
}

fn rank(letter: u8) usize {
    const best_order = "rvbgyo";
    return std.mem.findScalar(u8, best_order, letter) orelse best_order.len;
}

fn lessByRank(_: void, a: u8, b: u8) bool {
    return rank(a) < rank(b);
}

fn rearrangeInstr(gpa: Allocator, instructions: []const u8) ![]const u8 {
    const sorted = try gpa.dupe(u8, instructions);
    errdefer gpa.free(sorted);
    std.mem.sort(u8, sorted, {}, lessByRank);
    return sorted;
}
