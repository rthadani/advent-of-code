const std = @import("std");
const Allocator = std.mem.Allocator;

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const gpa = init.gpa;
    const raw = try std.Io.Dir.cwd().readFileAlloc(io, "../../data/2026/day04.txt", gpa, .limited(64 * 1024 * 1024));
    defer gpa.free(raw);

    //part 1
    var len: usize = 0;
    var it = std.mem.tokenizeScalar(u8, raw, '\n');
    while (it.next()) |l| {
        len += try instructionLength(gpa, l);
    }
    std.debug.print("part 1 {d} \n", .{len});

    //part 2
    const instruction = try std.mem.replaceOwned(u8, gpa, raw, "\n", "");
    defer gpa.free(instruction);
    std.debug.print("part 2 {d} \n", .{try instructionLength(gpa, instruction)});
}

fn instructionLength(gpa: Allocator, instruction: []const u8) !usize {
    var positions: [256]std.ArrayList(usize) = @splat(.empty);
    defer for (&positions) |*p| p.deinit(gpa);

    for (instruction, 0..) |c, i| {
        if (c != '?') try positions[c].append(gpa, i);
    }

    var length: usize = 0;
    for (positions) |p| {
        if (p.items.len > 0) length += 1;
    }
    if (length <= 1) {
        return 1;
    }

    // Each slot holds the letter that the pattern must have at that offset.
    const slots = try gpa.alloc(u8, instruction.len);
    defer gpa.free(slots);

    while (true) : (length += 1) {
        @memset(slots[0..length], '?');
        const fits = check: for (positions, 0..) |p, letter| {
            for (p.items) |i| {
                const slot = &slots[i % length];
                if (slot.* == '?') {
                    slot.* = @intCast(letter);
                } else if (slot.* != letter) {
                    break :check false;
                }
            }
        } else true;
        if (fits) return length;
    }
}
