const std = @import("std");

/// A structure with an array and a length, that can be used as a slice.
///
/// Useful to pass around small arrays whose exact size is only known at
/// runtime, but whose maximum size is known at comptime, without requiring
/// an `Allocator`.
pub fn BoundedArray(comptime buffer_capacity: usize, comptime T: type) type {
    return BoundedArrayAligned(buffer_capacity, T, .of(T));
}

/// Explicitly-aligned version of `BoundedArray`.
pub fn BoundedArrayAligned(
    comptime buffer_capacity: usize,
    comptime T: type,
    comptime alignment: std.mem.Alignment,
) type {
    // We often add 1 to the current length, which means allowing the max u32
    // integer as a possible capacity could lead to overflows.
    std.debug.assert(buffer_capacity < ~@as(u32, 0));

    const abu = alignment.toByteUnits();
    return struct {
        const Self = @This();

        buffer: [buffer_capacity]T align(abu) = undefined,
        len: usize = 0,

        // {{{ Initialization
        pub const empty: Self = Self{};

        pub fn init(len: usize) Self {
            std.debug.assert(len <= buffer_capacity);
            return Self{ .len = len };
        }

        /// Copy the content of an existing slice.
        pub fn fromSlice(m: []const T) Self {
            var list = init(m.len);
            @memcpy(list.slice(), m);
            return list;
        }
        // }}}
        // {{{ Slice conversion
        /// View the internal array as a slice whose size was previously set.
        pub fn slice(self: anytype) switch (@TypeOf(&self.buffer)) {
            *align(abu) [buffer_capacity]T => []align(abu) T,
            *align(abu) const [buffer_capacity]T => []align(abu) const T,
            else => unreachable,
        } {
            return self.buffer[0..self.len];
        }

        /// View the internal array as a constant slice whose size was
        /// previously set.
        pub fn constSlice(self: *const Self) []align(abu) const T {
            return self.slice();
        }
        // }}}
        // {{{ Get/set arbitrary indices
        pub fn get(self: *const Self, i: usize) T {
            return self.constSlice()[i];
        }

        pub fn getPtr(self: *Self, i: usize) *T {
            return &self.slice()[i];
        }

        pub fn getPtrConst(self: *const Self, i: usize) *const T {
            return &self.constSlice()[i];
        }

        /// Set the value of the element at index `i` of the slice.
        pub fn set(self: *Self, i: usize, item: T) void {
            self.slice()[i] = item;
        }
        // }}}
        // {{{ Appending
        /// Increase length by 1, returning pointer to the new item.
        /// Asserts that there is space for the new item.
        pub fn addOne(self: *Self) *T {
            return self.tryAddOne().?;
        }

        /// Fallible version of "addOne".
        pub fn tryAddOne(self: *Self) ?*T {
            if (self.len >= buffer_capacity) return null;
            self.len += 1;
            return &self.slice()[self.len - 1];
        }

        /// Extend the slice by 1 element.
        pub fn append(self: *Self, item: T) void {
            const new_item_ptr = self.addOne();
            new_item_ptr.* = item;
        }

        /// Fallible version of "append".
        pub fn tryAppend(self: *Self, item: T) bool {
            const new_item_ptr = self.tryAddOne() orelse return false;
            new_item_ptr.* = item;
            return true;
        }

        /// Extend the slice by many elements.
        pub fn appendMany(self: *Self, items: []const T) void {
            for (items) |item| self.append(item);
        }

        // }}}
        // {{{ Get/pop the last element
        pub fn last(self: *const Self) T {
            return self.get(self.len - 1);
        }

        pub fn lastPtr(self: *Self) *T {
            return self.getPtr(self.len - 1);
        }

        pub fn lastPtrConst(self: *const Self) *const T {
            return self.getPtrConst(self.len - 1);
        }

        /// Remove and return the last element from the slice, crashing if the
        /// slice is empty.
        pub fn pop(self: *Self) ?T {
            return self.tryPop().?;
        }

        /// Fallible version of "pop".
        pub fn tryPop(self: *Self) ?T {
            if (self.len == 0) return null;
            const item = self.get(self.len - 1);
            self.set(self.len - 1, undefined);
            self.len -= 1;
            return item;
        }
        // }}}
        // {{{ Removal
        /// Remove the element at index `i`, shift elements after index
        /// `i` forward, and return the removed element.
        /// Asserts the slice has at least one item.
        /// This operation is O(N).
        pub fn orderedRemove(self: *Self, i: usize) T {
            if (self.len == i + 1) return self.pop().?;
            const s = self.slice();
            const old_item = s[i];
            std.mem.copyForwards(T, s[i .. s.len - 1], s[i + 1 .. s.len]);
            s[s.len - 1] = undefined;
            self.len = s.len - 1;
            return old_item;
        }

        /// Remove the element at the specified index and return it. The empty
        /// slot is filled from the end of the slice. This operation is O(1).
        pub fn swapRemove(self: *Self, i: usize) T {
            if (self.len == i + 1) return self.pop().?;
            const old_item = self.get(i);
            self.set(i, self.pop().?);
            return old_item;
        }
        // }}}
        // {{{ Other mutations
        /// Insert `item` at index `i` by moving `slice[n .. slice.len]` to
        /// make room. This operation is O(N).
        pub fn insert(self: *Self, i: usize, item: T) void {
            _ = self.addOne();
            var s = self.slice();
            std.mem.copyBackwards(T, s[i + 1 .. s.len], s[i .. s.len - 1]);
            self.buffer[i] = item;
        }

        /// Remove all elements from the slice.
        pub fn clear(self: *Self) void {
            self.len = 0;
        }
        // }}}
    };
}

// What the fuck is this little-endian specific test??? Why is this here?????
test "BoundedArrayAligned" {
    var a = BoundedArrayAligned(4, u8, .@"16").init(0);
    a.append(0);
    a.append(0);
    a.append(255);
    a.append(255);

    const b = @as(*const [2]u16, @ptrCast(a.constSlice().ptr));
    try std.testing.expectEqual(@as(u16, 0), b[0]);
    try std.testing.expectEqual(@as(u16, 65535), b[1]);
}
