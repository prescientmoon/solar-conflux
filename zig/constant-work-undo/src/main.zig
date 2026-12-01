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
};

const max_history = 340;
const History = struct {
    states: [max_history]State = undefined,
    start: usize = 0,
    len: usize = 0,

    fn getPtr(self: *History, ix: usize) *State {
        return &self.states[@mod(self.start + ix, self.states.len)];
    }

    fn getPtrConst(self: *const History, ix: usize) *const State {
        return &self.states[@mod(self.start + ix, self.states.len)];
    }

    fn append(self: *History, state: State) void {
        self.getPtr(self.len).* = state;
        if (self.len == self.states.len) {
            self.start += 1;
        } else {
            self.len += 1;
        }
    }

    fn constIterator(self: *const History) ConstIterator {
        return .{ .history = self };
    }

    const ConstIterator = struct {
        history: *const History,
        at: usize = 0,

        fn next(self: *ConstIterator) ?*const State {
            if (self.at == self.history.len) return null;

            const res = self.history.getPtrConst(self.at);
            self.at += 1;
            return res;
        }
    };
};

const max_cells = 32;
const State = struct {
    cells: BoundedArray(max_cells, Cell) = .empty,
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
    history: History = .{},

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

                const gap_next = self.gapForwardsFrom(ix);
                const gap_prev = self.gapBackwardsFrom(ix);

                if (gap_next + gap_prev <= self.tilCurrent(ix + 1) + 2) {
                    _ = self.state.cells.orderedRemove(ix);
                    continue;
                } else if (self.isPigeon(ix)) break;
            }
        }
    }

    fn backwards(self: *Context) void {
        if (self.state.tick == 0) return;

        // Ensure we have something to pop
        {
            const last = self.state.cells.last();
            if (last.tick + 2 == self.state.tick) {
                self.spawnPigeon(self.state.cells.len - 1);
            }
        }

        const popped = self.state.cells.swapRemove(self.state.cells.len - 1);
        std.debug.assert(popped.tick == self.state.tick - 1);
        self.game = popped.snapshot;
        self.state.tick -= 1;
        self.state.sanityCheck();

        var ix: usize = 0;
        while (ix < self.state.cells.len) : (ix += 1) {
            const gap_next = self.gapForwardsFrom(ix);
            if (gap_next >= self.tilCurrent(ix + 1) + 2) {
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

var screenHeight: i32 = 0;

// The coordinates are flipped lol (I decided it looked better this way after
// the fact).
fn renderCell(x: u32, y: u32, color: rl.Color) void {
    const cell_padding = 1;
    const cell_size = 8;

    rl.drawRectangle(
        @intCast(y * cell_size + (y + 1) * cell_padding),
        screenHeight - cell_size - @as(i32, @intCast(x * cell_size + (x + 1) * cell_padding)),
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
    var ix: u32 = 0;
    var iter = history.constIterator();
    while (iter.next()) |entry| : (ix += 1) {
        renderState(entry, @intCast(ix));
    }
}

pub fn main(init: std.process.Init) anyerror!void {
    rl.initWindow(1024, 1024, "constant-work-undo");
    defer rl.closeWindow();

    rl.setTargetFPS(60);

    var context: Context = .{};

    var source: std.Random.IoSource = .{ .io = init.io };
    const rand = source.interface();

    var steps: isize = 0;
    while (!rl.windowShouldClose()) {
        for (0..4) |_| {
            if (steps == 0) {
                steps = rand.int(i4);
            }

            if (steps > 0) {
                if (context.state.cells.len == max_cells) {
                    steps = -64;
                } else {
                    context.forwards();
                    steps -= 1;
                }
            } else if (steps < 0) {
                if (context.state.cells.len == 0) {
                    steps = 128;
                } else {
                    context.backwards();
                    steps += 1;
                }
            }
        }

        // Draw
        rl.beginDrawing();
        defer rl.endDrawing();
        screenHeight = rl.getScreenHeight();

        rl.clearBackground(.white);
        renderHistory(&context.history);
    }
}
