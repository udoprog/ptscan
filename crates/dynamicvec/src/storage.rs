use std::mem::{self, MaybeUninit};

/// The unit of allocation, which gives the storage its alignment.
#[repr(C, align(16))]
struct Block(#[allow(dead_code)] MaybeUninit<[u8; 16]>);

/// Uninitialized bytes, aligned to 16 whatever the allocator.
pub(crate) struct Storage {
    /// Its length is always its capacity, so that growing it preserves every
    /// byte.
    blocks: Vec<Block>,
}

impl Storage {
    pub(crate) fn new() -> Self {
        Self { blocks: Vec::new() }
    }

    pub(crate) fn with_capacity(bytes: usize) -> Self {
        let mut this = Self::new();
        this.reserve(bytes);
        this
    }

    /// The number of bytes there is room for.
    #[inline]
    pub(crate) fn capacity(&self) -> usize {
        mem::size_of_val(self.blocks.as_slice())
    }

    /// Make room for at least `bytes` bytes in total.
    #[inline]
    pub(crate) fn reserve(&mut self, bytes: usize) {
        if bytes > self.capacity() {
            self.grow(bytes);
        }
    }

    #[cold]
    fn grow(&mut self, bytes: usize) {
        let len = self.blocks.len();

        // NB: `Vec::reserve` starts out at four blocks, which is a lot for the
        // many small collections made while scanning.
        let blocks = bytes
            .div_ceil(mem::size_of::<Block>())
            .max(len.saturating_mul(2));

        self.blocks.reserve_exact(blocks.saturating_sub(len));

        // Safety: a block is valid without being initialized.
        unsafe { self.blocks.set_len(self.blocks.capacity()) };
    }

    #[inline]
    pub(crate) fn as_ptr(&self) -> *const u8 {
        self.blocks.as_ptr().cast()
    }

    #[inline]
    pub(crate) fn as_mut_ptr(&mut self) -> *mut u8 {
        self.blocks.as_mut_ptr().cast()
    }
}
