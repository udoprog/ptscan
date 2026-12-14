//! [<img alt="github" src="https://img.shields.io/badge/github-udoprog/ptscan-8da0cb?style=for-the-badge&logo=github" height="20">](https://github.com/udoprog/ptscan)
//! [<img alt="crates.io" src="https://img.shields.io/crates/v/dynamicvec.svg?style=for-the-badge&color=fc8d62&logo=rust" height="20">](https://crates.io/crates/dynamicvec)
//! [<img alt="docs.rs" src="https://img.shields.io/badge/docs.rs-dynamicvec-66c2a5?style=for-the-badge&logoColor=white&logo=data:image/svg+xml;base64,PHN2ZyByb2xlPSJpbWciIHhtbG5zPSJodHRwOi8vd3d3LnczLm9yZy8yMDAwL3N2ZyIgdmlld0JveD0iMCAwIDUxMiA1MTIiPjxwYXRoIGZpbGw9IiNmNWY1ZjUiIGQ9Ik00ODguNiAyNTAuMkwzOTIgMjE0VjEwNS41YzAtMTUtOS4zLTI4LjQtMjMuNC0zMy43bC0xMDAtMzcuNWMtOC4xLTMuMS0xNy4xLTMuMS0yNS4zIDBsLTEwMCAzNy41Yy0xNC4xIDUuMy0yMy40IDE4LjctMjMuNCAzMy43VjIxNGwtOTYuNiAzNi4yQzkuMyAyNTUuNSAwIDI2OC45IDAgMjgzLjlWMzk0YzAgMTMuNiA3LjcgMjYuMSAxOS45IDMyLjJsMTAwIDUwYzEwLjEgNS4xIDIyLjEgNS4xIDMyLjIgMGwxMDMuOS01MiAxMDMuOSA1MmMxMC4xIDUuMSAyMi4xIDUuMSAzMi4yIDBsMTAwLTUwYzEyLjItNi4xIDE5LjktMTguNiAxOS45LTMyLjJWMjgzLjljMC0xNS05LjMtMjguNC0yMy40LTMzLjd6TTM1OCAyMTQuOGwtODUgMzEuOXYtNjguMmw4NS0zN3Y3My4zek0xNTQgMTA0LjFsMTAyLTM4LjIgMTAyIDM4LjJ2LjZsLTEwMiA0MS40LTEwMi00MS40di0uNnptODQgMjkxLjFsLTg1IDQyLjV2LTc5LjFsODUtMzguOHY3NS40em0wLTExMmwtMTAyIDQxLjQtMTAyLTQxLjR2LS42bDEwMi0zOC4yIDEwMiAzOC4ydi42em0yNDAgMTEybC04NSA0Mi41di03OS4xbDg1LTM4Ljh2NzUuNHptMC0xMTJsLTEwMiA0MS40LTEwMi00MS40di0uNmwxMDItMzguMiAxMDIgMzguMnYuNnoiPjwvcGF0aD48L3N2Zz4K" height="20">](https://docs.rs/dynamicvec)
//!
//! Lightweight dynamic Value storage who's exact type is determined at runtime.
//!
//! This modules provides a collection which behaves remarkably similar to,
//!  Vec<T>, where T is an enum. Except, it can store the discriminator
//! separately from the data (which saves on _a lot_ of storage).
//!
//! T in this case is something discriminated by an implementor of
//! `DynamicType`. At runtime, this determines the behavior of the `DynamicVec`.

use std::convert::TryFrom;
use std::{fmt, marker, mem, ptr};

use self::storage::Storage;

mod storage;

/// Convert one dynamic value into another.
///
/// We make this trait external to allow for additional data to be associated
/// with the conversion.
pub trait DynamicConverter<T>
where
    T: DynamicType,
{
    fn convert(&self, ty: T, from: T::Value) -> T::Value;
}

/// A type of element, determined at runtime.
///
/// Elements are stored back to back from an address aligned to 16 bytes, so an
/// element must not need a larger alignment than that, and its size must be a
/// multiple of its alignment.
pub trait DynamicType: fmt::Display + Copy + PartialEq {
    type Value;

    /// Get the size of the type.
    fn element_size(self) -> usize;

    /// Clone `len` consecutive elements from `src` into `dst`.
    ///
    /// # Safety
    ///
    /// `src` must point to `len` valid, initialized elements of this type, and
    /// `dst` must be valid for writes of as many. They must not overlap.
    unsafe fn clone_elements(self, src: *const u8, dst: *mut u8, len: usize);

    /// Perform an unchecked read which will clone the inner value.
    ///
    /// # Safety
    ///
    /// `ptr` must point to a valid, initialized element of this type.
    unsafe fn read_unchecked(self, ptr: *const u8) -> Self::Value;

    /// Write the given value to the unchecked memory location.
    ///
    /// # Safety
    ///
    /// `ptr` must be valid for writes of one element of this type.
    unsafe fn write_unchecked(self, ptr: *mut u8, value: Self::Value);

    /// Replace whatever is at the given pointer location, making sure it is
    /// dropped appropriately.
    ///
    /// # Safety
    ///
    /// `ptr` must point to a valid, initialized element of this type.
    unsafe fn replace_unchecked(self, ptr: *mut u8, value: Self::Value);

    /// Drop a single element correctly.
    ///
    /// # Safety
    ///
    /// `hole` must point to a valid, initialized element that is not used afterwards.
    unsafe fn drop_element(self, hole: *mut u8);

    /// Drop `len` consecutive elements.
    ///
    /// # Safety
    ///
    /// `data` must point to `len` valid, initialized elements that are not used
    /// afterwards.
    unsafe fn drop_elements(self, data: *mut u8, len: usize);
}

/// A dynamic collection of values, with the goal of supporting efficient delete
/// operations (through swap_remove), and as much contiguous memory as possible.
pub struct DynamicVec<T>
where
    T: DynamicType,
{
    ty: T,
    element_size: usize,
    /// Holds `len` elements of `element_size` bytes.
    data: Storage,
    len: usize,
}

impl<T> DynamicVec<T>
where
    T: DynamicType,
{
    /// Construct a new values collection.
    pub fn new(ty: T) -> Self {
        Self {
            ty,
            element_size: ty.element_size(),
            data: Storage::new(),
            len: 0,
        }
    }

    /// Creates a values collection with the given capacity.
    pub fn with_capacity(ty: T, cap: usize) -> Self {
        let element_size = ty.element_size();

        Self {
            ty,
            element_size,
            data: Storage::with_capacity(element_size.saturating_mul(cap)),
            len: 0,
        }
    }

    /// Construct a collection of `len` copies of `value`, or `None` if they
    /// are too large to store.
    ///
    /// # Safety
    ///
    /// A copy of the bytes of an element of type `ty` must be a valid element,
    /// so elements must not own anything.
    pub unsafe fn repeat(ty: T, value: T::Value, len: usize) -> Option<Self> {
        let element_size = ty.element_size();
        let total = element_size.checked_mul(len)?;
        isize::try_from(total).ok()?;

        let mut this = Self::with_capacity(ty, len);

        if total > 0 {
            let base = this.data.as_mut_ptr();
            ty.write_unchecked(base, value);

            let mut filled = element_size;

            while filled < total {
                let count = filled.min(total.saturating_sub(filled));
                ptr::copy_nonoverlapping(base, base.add(filled), count);
                filled = filled.saturating_add(count);
            }
        }

        this.len = len;
        Some(this)
    }

    /// Get the type of the collection.
    #[inline]
    pub fn ty(&self) -> T {
        self.ty
    }

    /// Get the size of a single element.
    #[inline]
    pub fn element_size(&self) -> usize {
        self.element_size
    }

    /// Convert the current collection in place.
    ///
    /// This allows for some neat optimizations, like avoiding an allocation in
    /// case we are shrinking the collection.
    pub fn convert_in_place<C>(&mut self, converter: &C, ty: T)
    where
        C: DynamicConverter<T>,
    {
        unsafe {
            if self.ty == ty {
                return;
            }

            let element_size = ty.element_size();

            // shrinking can be done in-place.
            if element_size <= self.element_size {
                let mut src = self.data.as_mut_ptr();
                let mut dst = src;

                // Leave the collection empty while it holds elements of both
                // types, so that a panicking `converter` only leaks them.
                let len = mem::take(&mut self.len);

                for _ in 0..len {
                    let v = self.ty.read_unchecked(src);
                    let v = converter.convert(ty, v);
                    // The value read is a clone, so the old element is still
                    // there to drop.
                    self.ty.drop_element(src);
                    ty.write_unchecked(dst, v);
                    src = src.add(self.element_size);
                    dst = dst.add(element_size);
                }

                self.ty = ty;
                self.element_size = element_size;
                self.len = len;
            } else {
                let mut new = DynamicVec::with_capacity(ty, self.len);

                for v in self.iter() {
                    let v = v.read();
                    let v = converter.convert(ty, v);
                    new.push(v);
                }

                *self = new;
            }
        }
    }

    /// Construct from an accessor iterator.
    pub fn extend<'a, I>(&mut self, it: I)
    where
        I: IntoIterator<Item = Accessor<'a, T>>,
    {
        // TODO: utilize more efficient copying where possible. Accessors are
        // pointers into another DynamicVec, and if we assert that type type is the
        // same we can in most cases perform a plain memcpy.

        for v in it {
            self.push(v.read());
        }
    }

    /// Current set of values is empty.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Get the length of the collection.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Clear the data from this container.
    pub fn clear(&mut self) {
        // Emptied first, so that a panicking drop only leaks elements.
        let len = mem::take(&mut self.len);

        // Safety: the first `len` elements are initialized, and no longer part
        // of the collection.
        unsafe { self.ty.drop_elements(self.data.as_mut_ptr(), len) };
    }

    /// Bytes used by this collection.
    pub fn bytes(&self) -> usize {
        self.len.saturating_mul(self.element_size)
    }

    /// Get the value at the given location.
    pub fn get(&self, index: usize) -> Option<T::Value> {
        // Safety note: We need to make sure we don't perform an operation which
        // overflows the data pointer.
        //
        // This is safe because the operation happens before a length check - if
        // an overflow was possible, it would have happened when we appended to
        // the collection.
        unsafe {
            if index >= self.len {
                return None;
            }

            let size = self.element_size;

            let ptr = self.data.as_ptr().add(index * size);
            let value = self.ty.read_unchecked(ptr);

            Some(value)
        }
    }

    /// Get accessor related to the given index.
    pub fn get_accessor(&self, index: usize) -> Option<Accessor<'_, T>> {
        // Safety note: We need to make sure we don't perform an operation which
        // overflows the data pointer.
        //
        // This is safe because the operation happens before a length check - if
        // an overflow was possible, it would have happened when we appended to
        // the collection.
        unsafe {
            if index >= self.len {
                return None;
            }

            let ptr = self.data.as_ptr().add(index * self.element_size);

            Some(Accessor {
                ty: self.ty,
                ptr,
                _marker: marker::PhantomData,
            })
        }
    }

    /// Get mutator related to the give position.
    ///
    /// # Safety
    /// The mutator allows mutation through a reference, among other things, the
    /// caller needs to make sure that:
    /// * Multiple mutators are not active to the same index.
    pub unsafe fn get_mutator_unsafe(&self, index: usize) -> Option<Mutator<'_, T>> {
        if index >= self.len {
            return None;
        }

        // Safety note: We need to make sure we don't perform an operation which
        // overflows the data pointer.
        //
        // This is safe because the operation happens before a length check - if
        // an overflow was possible, it would have happened when we appended to
        // the collection.
        let ptr = (self.data.as_ptr() as *mut u8).add(index * self.element_size);

        Some(Mutator {
            ty: self.ty,
            ptr,
            _marker: marker::PhantomData,
        })
    }

    /// Push the given value onto the values collection.
    ///
    /// # Panics
    ///
    /// This will panic if the value has an incompatible type.
    pub fn push(&mut self, value: T::Value) {
        unsafe {
            if self.element_size == 0 {
                self.len = self.len.checked_add(1).expect("length overflowed");
                return;
            }

            let start = self.bytes();
            self.data.reserve(start.saturating_add(self.element_size));

            let ptr = self.data.as_mut_ptr().add(start);
            self.ty.write_unchecked(ptr, value);
            self.len += 1;
        };
    }

    /// Append values from one collection to another,
    pub fn append(&mut self, other: &mut Self) {
        if self.ty != other.ty {
            panic!(
                "trying to append incompatible collection of type {} to type {}",
                other.ty, self.ty
            );
        }

        let start = self.bytes();
        let added = other.bytes();
        self.data.reserve(start.saturating_add(added));

        // Safety: there is room for `added` bytes past `start`, and the
        // elements are moved, since `other` is left empty.
        unsafe {
            let dst = self.data.as_mut_ptr().add(start);
            ptr::copy_nonoverlapping(other.data.as_ptr(), dst, added);
        }

        self.len += mem::take(&mut other.len);
    }

    /// Removes the element at the given index by swapping it with the element
    /// at the last place and truncating the collection.
    pub fn swap_remove(&mut self, index: usize) -> bool {
        // Safety note: We need to make sure we don't perform an operation which
        // overflows the data pointer.
        //
        // This is safe because the operation happens before a length check - if
        // an overflow was possible, it would have happened when we appended to
        // the collection.
        unsafe {
            if index >= self.len {
                return false;
            }

            if self.element_size == 0 {
                self.len -= 1;
                return true;
            }

            let base = self.data.as_mut_ptr();
            let hole = base.add(index * self.element_size);
            self.ty.drop_element(hole);

            self.len -= 1;

            if index < self.len {
                let from = base.add(self.len * self.element_size);
                ptr::copy_nonoverlapping(from, hole, self.element_size);
            }

            true
        }
    }

    /// Keep only the elements whose index `keep` accepts, dropping the others,
    /// in one pass which preserves the order of what is kept.
    ///
    /// `keep` is called once for every index, in ascending order.
    pub fn retain_by_index<F>(&mut self, mut keep: F)
    where
        F: FnMut(usize) -> bool,
    {
        let len = self.len;
        let element_size = self.element_size;

        if element_size == 0 {
            self.len = (0..len).filter(|&index| keep(index)).count();
            return;
        }

        // Restores a consistent collection however the loop ends: elements
        // not visited yet are moved down behind the ones kept, so a panicking
        // `keep` neither drops an element twice nor leaves a hole. Offsets are
        // in bytes, `write <= read <= vec.bytes()`.
        struct Guard<'a, T>
        where
            T: DynamicType,
        {
            vec: &'a mut DynamicVec<T>,
            read: usize,
            write: usize,
            kept: usize,
        }

        impl<T> Drop for Guard<'_, T>
        where
            T: DynamicType,
        {
            fn drop(&mut self) {
                let rest = self.vec.bytes().saturating_sub(self.read);
                let size = self.vec.element_size;

                if rest > 0 && self.read != self.write {
                    unsafe {
                        let base = self.vec.data.as_mut_ptr();
                        ptr::copy(base.add(self.read), base.add(self.write), rest);
                    }
                }

                self.vec.len = self.kept.saturating_add(rest / size);
            }
        }

        let mut guard = Guard {
            vec: self,
            read: 0,
            write: 0,
            kept: 0,
        };

        for index in 0..len {
            let Some(next) = guard.read.checked_add(element_size) else {
                break;
            };

            // Safety: `read..next` is an initialized element inside `data`,
            // and the element at `write <= read` was moved out or dropped
            // before it is overwritten.
            unsafe {
                let base = guard.vec.data.as_mut_ptr();
                let src = base.add(guard.read);

                if keep(index) {
                    if guard.write != guard.read {
                        ptr::copy_nonoverlapping(src, base.add(guard.write), element_size);
                    }

                    guard.write = guard.write.saturating_add(element_size);
                    guard.kept = guard.kept.saturating_add(1);
                    guard.read = next;
                } else {
                    // Visited before it is dropped, so a panicking drop does
                    // not drop it again.
                    guard.read = next;
                    guard.vec.ty.drop_element(src);
                }
            }
        }
    }

    /// Iterate over the current collection, providing accessors as we go.
    pub fn iter(&self) -> Iter<'_, T> {
        let len = self.len.checked_mul(self.element_size).expect("overflow");

        Iter {
            ty: self.ty,
            start: self.data.as_ptr(),
            end: unsafe { self.data.as_ptr().add(len) },
            element_size: self.element_size,
            _marker: marker::PhantomData,
        }
    }

    /// Iterate over the current collection, providing copies of the underlying
    /// value as we go.
    pub fn iter_copied(&self) -> IterCopied<'_, T>
    where
        T::Value: Copy,
    {
        let len = self.len.checked_mul(self.element_size).expect("overflow");

        IterCopied {
            ty: self.ty,
            start: self.data.as_ptr(),
            end: unsafe { self.data.as_ptr().add(len) },
            element_size: self.element_size,
            _marker: marker::PhantomData,
        }
    }

    /// Iterate mutably over the current collection.
    pub fn iter_mut(&mut self) -> IterMut<'_, T> {
        let len = self.len.checked_mul(self.element_size).expect("overflow");

        IterMut {
            ty: self.ty,
            start: self.data.as_mut_ptr(),
            end: unsafe { self.data.as_mut_ptr().add(len) },
            element_size: self.element_size,
            _marker: marker::PhantomData,
        }
    }
}

impl<T> Clone for DynamicVec<T>
where
    T: DynamicType,
{
    fn clone(&self) -> Self {
        let mut data = Storage::with_capacity(self.bytes());

        // Safety: `data` has room for the elements, which are all initialized.
        unsafe {
            self.ty
                .clone_elements(self.data.as_ptr(), data.as_mut_ptr(), self.len);
        }

        Self {
            ty: self.ty,
            element_size: self.element_size,
            data,
            len: self.len,
        }
    }
}

impl<T> Drop for DynamicVec<T>
where
    T: DynamicType,
{
    fn drop(&mut self) {
        self.clear();
    }
}

pub struct Accessor<'a, T> {
    pub ty: T,
    ptr: *const u8,
    _marker: marker::PhantomData<&'a ()>,
}

unsafe impl<T> Send for Accessor<'_, T> where T: Send {}
unsafe impl<T> Sync for Accessor<'_, T> where T: Sync {}

impl<T> Accessor<'_, T>
where
    T: DynamicType,
{
    /// Read the corresponding value stored in the current accessor location.
    #[inline]
    pub fn read(&self) -> T::Value {
        unsafe { self.ty.read_unchecked(self.ptr) }
    }
}

pub struct Iter<'a, T> {
    ty: T,
    start: *const u8,
    end: *const u8,
    element_size: usize,
    _marker: marker::PhantomData<&'a mut ()>,
}

impl<'a, T> Iterator for Iter<'a, T>
where
    T: Copy,
{
    type Item = Accessor<'a, T>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.start >= self.end {
            return None;
        }

        let accessor = Accessor {
            ty: self.ty,
            ptr: self.start,
            _marker: marker::PhantomData,
        };

        self.start = unsafe { self.start.add(self.element_size) };
        Some(accessor)
    }
}

pub struct IterCopied<'a, T> {
    ty: T,
    start: *const u8,
    end: *const u8,
    element_size: usize,
    _marker: marker::PhantomData<&'a mut ()>,
}

impl<'a, T> Iterator for IterCopied<'a, T>
where
    T: DynamicType,
    T::Value: Copy,
{
    type Item = T::Value;

    fn next(&mut self) -> Option<Self::Item> {
        if self.start >= self.end {
            return None;
        }

        unsafe {
            let value = self.ty.read_unchecked(self.start);
            self.start = self.start.add(self.element_size);
            Some(value)
        }
    }
}

pub struct Mutator<'a, T> {
    pub ty: T,
    ptr: *mut u8,
    _marker: marker::PhantomData<&'a mut ()>,
}

unsafe impl<T> Send for Mutator<'_, T> where T: Send {}

impl<T> Mutator<'_, T>
where
    T: DynamicType,
{
    /// Write the corresponding value to the mutator location.
    #[inline]
    pub fn write(&mut self, value: T::Value) {
        unsafe { self.ty.replace_unchecked(self.ptr, value) }
    }

    /// Read the corresponding value stored in the mutator location.
    #[inline]
    pub fn read(&self) -> T::Value {
        unsafe { self.ty.read_unchecked(self.ptr) }
    }
}

pub struct IterMut<'a, T> {
    ty: T,
    start: *mut u8,
    end: *mut u8,
    element_size: usize,
    _marker: marker::PhantomData<&'a mut ()>,
}

impl<'a, T> Iterator for IterMut<'a, T>
where
    T: Copy,
{
    type Item = Mutator<'a, T>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.start >= self.end {
            return None;
        }

        let mutator = Mutator {
            ty: self.ty,
            ptr: self.start,
            _marker: marker::PhantomData,
        };

        self.start = unsafe { self.start.add(self.element_size) };
        Some(mutator)
    }
}

#[cfg(test)]
mod tests {
    use super::{DynamicConverter, DynamicType, DynamicVec};
    use std::panic::{catch_unwind, AssertUnwindSafe};
    use std::rc::Rc;
    use std::{fmt, ptr};

    #[derive(Clone, Copy, PartialEq)]
    enum Ty {
        Bytes3,
        Wide,
        Shared,
    }

    #[derive(Debug, Clone, PartialEq)]
    enum Val {
        Bytes3([u8; 3]),
        Wide(u128),
        Shared(Rc<()>),
    }

    impl fmt::Display for Ty {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.write_str("test type")
        }
    }

    impl DynamicType for Ty {
        type Value = Val;

        fn element_size(self) -> usize {
            match self {
                Ty::Bytes3 => 3,
                Ty::Wide => 16,
                Ty::Shared => std::mem::size_of::<Rc<()>>(),
            }
        }

        unsafe fn clone_elements(self, src: *const u8, dst: *mut u8, len: usize) {
            for n in 0..len {
                let offset = n * self.element_size();
                self.write_unchecked(dst.add(offset), self.read_unchecked(src.add(offset)));
            }
        }

        unsafe fn read_unchecked(self, ptr: *const u8) -> Val {
            match self {
                Ty::Bytes3 => Val::Bytes3(ptr::read(ptr as *const _)),
                Ty::Wide => Val::Wide(ptr::read(ptr as *const _)),
                Ty::Shared => Val::Shared(Rc::clone(&*(ptr as *const Rc<()>))),
            }
        }

        unsafe fn write_unchecked(self, ptr: *mut u8, value: Val) {
            match (self, value) {
                (Ty::Bytes3, Val::Bytes3(v)) => ptr::write(ptr as *mut _, v),
                (Ty::Wide, Val::Wide(v)) => ptr::write(ptr as *mut _, v),
                (Ty::Shared, Val::Shared(v)) => ptr::write(ptr as *mut _, v),
                _ => panic!("mismatched value"),
            }
        }

        unsafe fn replace_unchecked(self, ptr: *mut u8, value: Val) {
            self.drop_element(ptr);
            self.write_unchecked(ptr, value);
        }

        unsafe fn drop_element(self, hole: *mut u8) {
            if let Ty::Shared = self {
                ptr::drop_in_place(hole as *mut Rc<()>);
            }
        }

        unsafe fn drop_elements(self, data: *mut u8, len: usize) {
            for n in 0..len {
                self.drop_element(data.add(n * self.element_size()));
            }
        }
    }

    struct Convert<F>(F);

    impl<F> DynamicConverter<Ty> for Convert<F>
    where
        F: Fn() -> Val,
    {
        fn convert(&self, _: Ty, _: Val) -> Val {
            (self.0)()
        }
    }

    fn shared(value: &Rc<()>, len: usize) -> DynamicVec<Ty> {
        let mut values = DynamicVec::new(Ty::Shared);

        for _ in 0..len {
            values.push(Val::Shared(value.clone()));
        }

        values
    }

    #[test]
    fn push_elements_not_dividing_the_capacity() {
        let mut values = DynamicVec::new(Ty::Bytes3);

        for n in 0..100u8 {
            values.push(Val::Bytes3([n, n + 1, n + 2]));
            assert!(values.bytes() <= values.data.capacity());
        }

        assert_eq!(values.len(), 100);

        for (n, value) in (0..100u8).zip(values.iter()) {
            assert_eq!(value.read(), Val::Bytes3([n, n + 1, n + 2]));
        }
    }

    #[test]
    fn convert_in_place_drops_old_elements() {
        let value = Rc::new(());
        let mut values = shared(&value, 4);
        assert_eq!(Rc::strong_count(&value), 5);

        values.convert_in_place(&Convert(|| Val::Bytes3([1, 2, 3])), Ty::Bytes3);

        assert_eq!(Rc::strong_count(&value), 1);
        assert_eq!(values.bytes(), 4 * 3);
        assert!(values.iter().all(|v| v.read() == Val::Bytes3([1, 2, 3])));
    }

    #[test]
    fn convert_in_place_survives_a_panic() {
        let value = Rc::new(());
        let mut values = shared(&value, 4);
        let calls = std::cell::Cell::new(0);

        let convert = Convert(|| {
            calls.set(calls.get() + 1);
            assert!(calls.get() < 3, "stop");
            Val::Bytes3([0xff; 3])
        });

        let result = catch_unwind(AssertUnwindSafe(|| {
            values.convert_in_place(&convert, Ty::Bytes3);
        }));

        assert!(result.is_err());
        assert!(values.is_empty());
        assert_eq!(values.bytes(), 0);
    }

    #[test]
    fn clear_drops_elements() {
        let value = Rc::new(());
        let mut values = shared(&value, 4);

        values.clear();

        assert_eq!(Rc::strong_count(&value), 1);
        assert!(values.is_empty());
        assert_eq!(values.bytes(), 0);
    }

    #[test]
    fn elements_are_aligned() {
        let mut values = DynamicVec::new(Ty::Wide);
        assert_eq!(values.data.as_ptr().align_offset(16), 0);

        for n in 0..100 {
            values.push(Val::Wide(n));
            assert_eq!(values.data.as_ptr().align_offset(16), 0);
        }

        assert!((0..100)
            .zip(values.iter())
            .all(|(n, v)| v.read() == Val::Wide(n)));
    }

    #[test]
    fn append_moves_elements() {
        let value = Rc::new(());
        let mut values = shared(&value, 3);
        let mut other = shared(&value, 4);

        values.append(&mut other);

        assert_eq!((values.len(), other.len()), (7, 0));
        assert_eq!(Rc::strong_count(&value), 8);
        drop(other);
        assert_eq!(Rc::strong_count(&value), 8);
        drop(values);
        assert_eq!(Rc::strong_count(&value), 1);
    }

    #[test]
    fn clone_owns_its_elements() {
        let value = Rc::new(());
        let values = shared(&value, 3);
        let copy = values.clone();

        assert_eq!(Rc::strong_count(&value), 7);
        drop(values);
        assert_eq!(copy.len(), 3);
        assert_eq!(Rc::strong_count(&value), 4);
    }

    #[test]
    fn repeat_fills_every_element() {
        for len in [0, 1, 2, 7, 64] {
            let values =
                unsafe { DynamicVec::repeat(Ty::Bytes3, Val::Bytes3([1, 2, 3]), len) }.unwrap();

            assert_eq!((values.len(), values.bytes()), (len, len * 3));
            assert_eq!(values.iter().count(), len);
            assert!(values.iter().all(|v| v.read() == Val::Bytes3([1, 2, 3])));
        }

        let huge = unsafe { DynamicVec::repeat(Ty::Wide, Val::Wide(1), usize::MAX / 16) };
        assert!(huge.is_none());
    }
}
