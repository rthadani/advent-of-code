const std = @import("std");
const Allocator = std.mem.Allocator;

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const gpa = init.gpa;

    const raw = try std.Io.Dir.cwd().readFileAlloc(io, "../../data/2026/day03.txt", gpa, .limited(64 * 1024 * 1024));
    defer gpa.free(raw);

    var list: std.ArrayList([]const u8) = .empty;
    errdefer list.deinit(gpa);

    var it = std.mem.splitScalar(u8, raw, '\n');
    while (it.next()) |line| try list.append(gpa, line);
    const rows = try list.toOwnedSlice(gpa);
    defer gpa.free(rows);

    //part 1;
    std.debug.print("part 1 {d}\n", .{findSquares(rows)});
    std.debug.print("part 2 {d}\n", .{try findRotatedSquares(gpa, rows)});
}

fn findSquares(rows: []const []const u8) u64 {
    var count: u64 = 0;
    for (rows, 0..) |row, y| {
        for (row, 0..) |c, x| {
            if (c != '#') continue;
            for (row[x + 1 ..], x + 1..) |right, rx| {
                if (right != '#') continue;
                const distance = rx - x;
                if (isMark(rows, x, y + distance) and isMark(rows, rx, y + distance)) {
                    count += 1;
                }
            }
        }
    }
    return count;
}

fn isMark(rows: []const []const u8, x: usize, y: usize) bool {
    return y < rows.len and x < rows[y].len and rows[y][x] == '#';
}

fn findRotatedSquares(gpa: Allocator, rows: []const []const u8) !u64 {
    var marks: std.ArrayList([2]i64) = .empty;
    defer marks.deinit(gpa);
    for (rows, 0..) |row, y| {
        for (row, 0..) |c, x| {
            if (c == '#') try marks.append(gpa, .{ @intCast(x), @intCast(y) });
        }
    }

    var count: u64 = 0;
    for (marks.items) |a| {
        for (marks.items) |b| {
            const dx = b[0] - a[0];
            const dy = b[1] - a[1];
            if (dx == 0 and dy == 0) continue;
            // Rotating the edge a to b by 90 degrees gives the other two corners.
            // a = (1,0) (0, 1) (2,1) (1,2)
            if (isMarkAt(rows, a[0] - dy, a[1] + dx) and isMarkAt(rows, b[0] - dy, b[1] + dx)) count += 1;
        }
    }
    // Each square is found once from each of its four edges.
    return count / 4;
}

fn isMarkAt(rows: []const []const u8, x: i64, y: i64) bool {
    if (x < 0 or y < 0) return false;
    return isMark(rows, @intCast(x), @intCast(y));
}
