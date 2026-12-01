const std = @import("std");
const rl = @import("raylib");
const BoundedArray = @import("bounded_array.zig").BoundedArray;

const Tick = u32;

const GameState = struct {
    payload: u32 = 0,

    const initial: GameState = .{};

    fn update(self: *GameState) void {
        self.payload = std.hash.int(self.payload);
    }
};

const Cell = struct {
    snapshot: GameState,
    tick: Tick,
    is_pigeon: bool = false,
    is_boundary: bool = false,
};

const History = BoundedArray(1024, State);
const State = struct {
    cells: BoundedArray(32, Cell) = .empty,
    tick: Tick = 0,

    // Checks a fer of the base invariants of the data structure. Notably, this
    // will only check those that are preserved even in the middle of any of the
    // more complicated operations.
    fn sanityCheck(self: *const State) void {
        // Ticks are sorted and in range
        for (0..self.cells.len) |ix| {
            const curr = self.cells.get(ix);
            std.debug.assert(curr.tick < self.tick);
            if (ix == 0) continue;
            const prev = self.cells.get(ix - 1);
            std.debug.assert(prev.tick < curr.tick);
        }
    }
};

const Context = struct {
    state: State = .{},
    game: GameState = .initial,

    // Here for rendering purposes
    history: History = .empty,

    fn forwards(self: *Context) void {
        self.state.cells.append(.{
            .snapshot = self.game,
            .tick = self.state.tick,
        });

        self.state.tick += 1;
        self.game.update();
        self.state.sanityCheck();

        self.simplify();
        self.history.append(self.state);
    }

    fn gapForwardsFrom(self: *const Context, ix: usize) u32 {
        if (ix >= self.state.cells.len) return 0;
        const at = self.state.cells.get(ix).tick;
        if (ix == self.state.cells.len - 1) return self.state.tick - at;
        return self.state.cells.get(ix + 1).tick - at;
    }

    fn gapBackwardsFrom(self: *const Context, ix: usize) u32 {
        if (ix == 0) return 0;
        return self.gapForwardsFrom(ix - 1);
    }

    fn tilCurrent(self: *const Context, ix: usize) u32 {
        if (ix >= self.state.cells.len) return 0;
        const curr = self.state.cells.get(ix);
        return self.state.tick - curr.tick;
    }

    fn isBoundary(self: *const Context, ix: usize) bool {
        const curr_gap = self.gapForwardsFrom(ix);
        return self.tilCurrent(ix + 1) == curr_gap;
    }

    fn isPigeon(self: *const Context, ix: usize) bool {
        if (ix >= self.state.cells.len) return false;
        return self.state.cells.get(ix).is_pigeon;
    }

    fn simplify(self: *Context) void {
        if (self.state.cells.len <= 1) return;

        {
            var ix: usize = self.state.cells.len - 1;
            while (ix > 0) : (ix -= 1) {
                defer self.state.sanityCheck();

                const curr_gap = self.gapForwardsFrom(ix);
                const prev_gap = self.gapBackwardsFrom(ix);

                if (curr_gap + prev_gap <= self.tilCurrent(ix + 1) + 2) {
                    _ = self.state.cells.orderedRemove(ix);
                    continue;
                } else if (self.isPigeon(ix)) break;
            }
        }
    }

    fn debugFlags(self: *Context) void {
        for (self.state.cells.slice(), 0..) |*curr, ix| {
            curr.is_boundary = self.isBoundary(ix);
        }
    }

    fn backwards(self: *Context) void {
        if (self.state.tick == 0) return;

        // Ensure we have something to pop
        {
            const last = self.state.cells.last();
            if (last.tick + 2 == self.state.tick) {
                self.spawnPigeon(self.state.cells.len - 1);
            } else if (last.tick + 1 != self.state.tick) {
                std.log.err("Weird tick difference: {} and {}", .{ last.tick, self.state.tick });
                return;
            }
        }

        const popped = self.state.cells.swapRemove(self.state.cells.len - 1);
        std.debug.assert(popped.tick == self.state.tick - 1);
        self.game = popped.snapshot;
        self.state.tick -= 1;
        self.state.sanityCheck();

        var ix: usize = 0;
        while (ix < self.state.cells.len) : (ix += 1) {
            const curr = self.state.cells.get(ix);
            const curr_gap = self.gapForwardsFrom(ix);
            const to_present = self.state.tick - curr.tick - curr_gap;
            // std.log.debug("{} {} {} {} {}", .{ ix, curr.tick, self.state.tick, curr_gap, to_present });
            if (curr_gap >= to_present + 2) {
                self.spawnPigeon(ix);
                ix += 1;
            }
        }

        self.simplify();
        self.history.append(self.state);
    }

    fn spawnPigeon(self: *Context, ix: usize) void {
        const curr = self.state.cells.getPtr(ix);
        if (curr.tick + 1 >= self.state.tick) return;

        var copy = curr.snapshot;
        copy.update();

        const new: Cell = .{
            .snapshot = copy,
            .tick = curr.tick + 1,
            .is_pigeon = true,
        };

        if (ix + 1 < self.state.cells.len) {
            const next = self.state.cells.get(ix + 1);
            if (next.tick == new.tick) {
                std.debug.assert(std.meta.eql(next.snapshot, new.snapshot));
                return;
            }
        }

        const gap_prev = self.gapBackwardsFrom(ix);
        const gap_next = self.gapForwardsFrom(ix);

        self.state.cells.insert(ix + 1, new);

        if (curr.is_pigeon) {
            if (gap_prev == gap_next) {
                curr.is_pigeon = false;
            } else {
                _ = self.state.cells.orderedRemove(ix);
            }
        }

        self.state.sanityCheck();
    }
};

fn renderCell(x: u32, y: u32, color: rl.Color) void {
    const cell_padding = 1;
    const cell_size = 10;

    rl.drawRectangle(
        @intCast(x * cell_size + (x + 1) * cell_padding),
        @intCast(y * cell_size + (y + 1) * cell_padding),
        cell_size,
        cell_size,
        color,
    );
}

fn renderState(state: *const State, y: u32) void {
    var current_tick: Tick = 0;
    for (state.cells.constSlice()) |*cell| {
        while (current_tick < cell.tick) {
            current_tick += 1;
            renderCell(current_tick, y, .light_gray);
        }

        renderCell(
            current_tick,
            y,
            if (cell.is_pigeon) .blue else .black,
        );
    }

    while (current_tick < state.tick) {
        current_tick += 1;
        renderCell(current_tick, y, .light_gray);
    }

    renderCell(state.tick, y, .red);
}

fn renderHistory(history: *const History) void {
    for (history.constSlice(), 0..) |*entry, ix| renderState(entry, @intCast(ix));
}

pub fn main() anyerror!void {
    const screenWidth = 800;
    const screenHeight = 450;

    rl.initWindow(screenWidth, screenHeight, "constant-work-undo");
    defer rl.closeWindow();

    rl.setTargetFPS(60);

    var context: Context = .{};

    for (0..64) |_| {
        context.forwards();
    }
    for (0..64) |_| {
        context.backwards();
    }
    for (0..50) |_| {
        context.forwards();
    }
    for (0..30) |_| {
        context.backwards();
    }
    for (0..10) |_| {
        context.forwards();
    }

    while (!rl.windowShouldClose()) {
        // Update

        // Draw
        rl.beginDrawing();
        defer rl.endDrawing();

        rl.clearBackground(.white);
        renderHistory(&context.history);
    }
}
