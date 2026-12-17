//! The engine's allocator: the system one, with the small blocks it frees kept on a
//! list per thread and size. Per-group rules make and drop several one-value vectors
//! per group, and `malloc()` was close to half their time.

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::UnsafeCell;

/// Blocks of 16, 32, ... `STEP * CLASSES` bytes are kept, the rest goes to the system.
const STEP: usize = 16;
const CLASSES: usize = 32;
/// The most blocks kept per size, so a burst of frees is still given back.
const KEPT: u32 = 256;

/// A kept block holds the address of the next one in its first word.
#[derive(Clone, Copy)]
struct List {
    head: *mut u8,
    len: u32,
}

thread_local! {
    // No destructor, so it can be used for as long as the thread allocates; the engine's
    // worker threads live as long as the session, so none leaves its lists behind.
    static FREE: UnsafeCell<[List; CLASSES]> =
        const { UnsafeCell::new([List { head: std::ptr::null_mut(), len: 0 }; CLASSES]) };
}

pub struct Small;

/// The list `layout` belongs to, and the layout every block of that list has.
fn class(layout: Layout) -> Option<(usize, Layout)> {
    let (size, align) = (layout.size(), layout.align());
    if size == 0 || size > STEP * CLASSES || align > STEP {
        return None;
    }
    let k = (size - 1) / STEP;
    // SAFETY: a power of two, and a size far from overflow.
    Some((k, unsafe {
        Layout::from_size_align_unchecked((k + 1) * STEP, STEP)
    }))
}

// SAFETY: every block comes from `System` with the layout `class()` gives for the one
// asked for (at least as large and as aligned), and goes back to it with the same; a
// block on a list is owned by that list alone, and a list is only reached from its own
// thread, by code that neither allocates nor unwinds.
unsafe impl GlobalAlloc for Small {
    #[inline]
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let Some((k, whole)) = class(layout) else {
            return System.alloc(layout);
        };
        FREE.with(|f| {
            let l = &mut (*f.get())[k];
            if l.head.is_null() {
                return System.alloc(whole);
            }
            let p = l.head;
            l.head = p.cast::<*mut u8>().read();
            l.len -= 1;
            p
        })
    }

    #[inline]
    unsafe fn dealloc(&self, p: *mut u8, layout: Layout) {
        let Some((k, whole)) = class(layout) else {
            return System.dealloc(p, layout);
        };
        FREE.with(|f| {
            let l = &mut (*f.get())[k];
            if l.len == KEPT {
                return System.dealloc(p, whole);
            }
            p.cast::<*mut u8>().write(l.head);
            l.head = p;
            l.len += 1;
        });
    }

    #[inline]
    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        if class(layout).is_none() {
            return System.alloc_zeroed(layout);
        }
        let p = self.alloc(layout);
        if !p.is_null() {
            p.write_bytes(0, layout.size());
        }
        p
    }

    #[inline]
    unsafe fn realloc(&self, p: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        // SAFETY: the caller gives a size that is valid with this alignment.
        let new = Layout::from_size_align_unchecked(size, layout.align());
        match (class(layout), class(new)) {
            (None, None) => System.realloc(p, layout, size),
            (Some((a, _)), Some((b, _))) if a == b => p,
            _ => {
                let q = self.alloc(new);
                if !q.is_null() {
                    std::ptr::copy_nonoverlapping(p, q, layout.size().min(size));
                    self.dealloc(p, layout);
                }
                q
            }
        }
    }
}
