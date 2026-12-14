//! Lightweight dynamic Address storage who's exact type is determined at runtime.
//!
//! This modules provides a collection which behaves remarkably similar to,
//!  Vec<T>, where T is an enum. Except, it can store the discriminator
//! separately from the data (which saves on _a lot_ of storage).
//!
//! T in this case is `Address`, and the discriminator is `PointerWidth`. Combined this
//! means we can store dynamically determined address with much less memory.

use crate::{Address, PointerWidth};
use dynamicvec::{DynamicType, DynamicVec};
use std::ptr;

impl DynamicType for PointerWidth {
    type Value = Address;

    fn element_size(self) -> usize {
        PointerWidth::size(self)
    }

    #[inline]
    unsafe fn clone_elements(self, src: *const u8, dst: *mut u8, len: usize) {
        ptr::copy_nonoverlapping(src, dst, len.saturating_mul(self.size()));
    }

    #[inline]
    unsafe fn read_unchecked(self, ptr: *const u8) -> Self::Value {
        PointerWidth::read_unchecked(self, ptr)
    }

    #[inline]
    unsafe fn write_unchecked(self, ptr: *mut u8, value: Self::Value) {
        PointerWidth::write_unchecked(self, ptr, value)
    }

    #[inline]
    unsafe fn replace_unchecked(self, ptr: *mut u8, value: Self::Value) {
        self.write_unchecked(ptr, value)
    }

    /// No need to drop any kind since it's all inlined.
    #[inline]
    unsafe fn drop_element(self, _: *mut u8) {}
    #[inline]
    unsafe fn drop_elements(self, _: *mut u8, _: usize) {}
}

pub type Addresses = DynamicVec<PointerWidth>;
