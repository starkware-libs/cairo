//! Vector-like storage collection for persisting data in contract storage.
//!
//! This module provides a vector-like collection that stores elements in contract storage.
//! Unlike memory arrays, storage vectors persist data onchain, meaning that values can be retrieved
//! even after the end of the current context.
//!
//! # Storage Layout
//!
//! A storage vector consists of two parts:
//! - The vector length stored at the base storage address (`sn_keccak(variable_name)`)
//! - The elements stored at addresses computed as `h(base_address, index)` where:
//!   - `h` is the Pedersen hash function
//!   - `index` is the element's position in the vector
//!
//! # Interacting with [`Vec`]
//!
//! Storage vectors can be accessed through two sets of traits:
//!
//! 1. Read-only access using `VecTrait`:
//!    ```
//!    // Get length
//!    let len = self.my_vec.len();
//!
//!    // Read element (panics if out of bounds)
//!    let value = self.my_vec.at(0).read();
//!
//!    // Read element (returns Option)
//!    let maybe_value: Option<u256> = self.my_vec.get(0).map(|ptr| ptr.read());
//!    ```
//!
//! 2. Mutable access using `MutableVecTrait`:
//!    ```
//!    // Append new element using push
//!    self.my_vec.push(value);
//!
//!    // Allocate space for a new element (useful for nested vectors)
//!    let new_slot = self.my_vec.allocate();
//!
//!    // Modify existing element
//!    self.my_vec.at(0).write(new_value);
//!    ```
//!
//! # Examples
//!
//! Basic usage:
//!
//! ```
//! use starknet::storage::{Vec, VecTrait, MutableVecTrait, StoragePointerReadAccess,
//! StoragePointerWriteAccess};
//!
//! #[storage]
//! struct Storage {
//!     numbers: Vec<u256>,
//! }
//!
//! fn store_number(ref self: ContractState, number: u256) {
//!     // Append new number
//!     self.numbers.push(number);
//!
//!     // Read first number
//!     let first = self.numbers[0].read();
//!
//!     // Get current length
//!     let size = self.numbers.len();
//! }
//! ```
//!
//! Loading the numbers into a memory array:
//!
//! ```
//! use starknet::storage::{Vec, VecTrait, StoragePointerReadAccess};
//!
//! fn to_array(self: @ContractState) -> Array<u256> {
//!     let mut arr = array![];
//!
//!     let len = self.numbers.len();
//!     for i in 0..len {
//!         arr.append(self.numbers[i].read());
//!     }
//!     arr
//! }
//! ```
use core::hash::HashStateTrait;
use core::ops::Range;
use super::path::{PathOf, StoragePath, StoragePathTrait, StoragePathUpdateTrait};
use super::v1::{ReadVec, WriteVec};
use super::{
    Mutable, StorageAsPointer, StoragePointer0Offset, StoragePointerReadAccess,
    StoragePointerWriteAccess,
};

/// Trait for turning collection of values into an iterator over a specific range.
pub trait IntoIterRange<T> {
    type IntoIter;
    impl Iterator: Iterator<Self::IntoIter>;
    /// Creates an iterator over a range from a collection.
    fn into_iter_range(self: T, range: core::ops::Range<u64>) -> Self::IntoIter;
    /// Creates an iterator over the full range of a collection.
    fn into_iter_full_range(self: T) -> Self::IntoIter;
}

/// Represents a dynamic array in contract storage.
///
/// This type is zero-sized and cannot be instantiated.
/// Vectors can only be used in storage contexts and manipulated using the associated `VecTrait`
/// and `MutableVecTrait` traits.
#[phantom]
pub struct Vec<T> {}

impl VecDrop<T> of Drop<Vec<T>> {}
impl VecCopy<T> of Copy<Vec<T>> {}

/// Implement `as_ptr` for `Vec`.
pub(crate) impl VecAsPointer<
    T, H, +Copy<H>, +HashStateTrait<H>[Output: felt252],
> of StorageAsPointer<StoragePath<Vec<T>, H>> {
    type Value = u64;
    fn as_ptr(self: @StoragePath<Vec<T>, H>) -> StoragePointer0Offset<u64> {
        StoragePointer0Offset { __storage_pointer_address__: (*self).finalize() }
    }
}

/// Implement `as_ptr` for `Mutable<Vec>`.
pub(crate) impl MutableVecAsPointer<
    T, H, +Copy<H>, +HashStateTrait<H>[Output: felt252],
> of StorageAsPointer<StoragePath<Mutable<Vec<T>>, H>> {
    type Value = Mutable<u64>;
    fn as_ptr(self: @StoragePath<Mutable<Vec<T>>, H>) -> StoragePointer0Offset<Mutable<u64>> {
        StoragePointer0Offset { __storage_pointer_address__: (*self).finalize() }
    }
}

/// The path of an element inherits the vector's mutability.
pub(crate) trait VecInfo<T> {
    type Element;
}

impl VecInfoImpl<T> of VecInfo<Vec<T>> {
    type Element = T;
}

impl MutableVecInfoImpl<T> of VecInfo<Mutable<Vec<T>>> {
    type Element = Mutable<T>;
}

pub(crate) fn get<
    T,
    H,
    impl V: VecInfo<T>,
    +Copy<H>,
    +Drop<H>,
    +HashStateTrait<H>,
    +StoragePointerReadAccess<StoragePath<T, H>>[Value: u64],
>(
    vec: StoragePath<T, H>, index: u64,
) -> Option<StoragePath<V::Element, H>> {
    let vec_len: u64 = vec.read();
    if index < vec_len {
        Some(vec.update(index))
    } else {
        None
    }
}

pub(crate) fn at<
    T,
    H,
    impl V: VecInfo<T>,
    +Copy<H>,
    +Drop<H>,
    +HashStateTrait<H>,
    +StoragePointerReadAccess<StoragePath<T, H>>[Value: u64],
>(
    vec: StoragePath<T, H>, index: u64,
) -> StoragePath<V::Element, H> {
    assert!(index < vec.read(), "Index out of bounds");
    vec.update(index)
}

pub(crate) fn pop<
    T, H, +Copy<H>, +Drop<H>, +HashStateTrait<H>[Output: felt252], +Drop<T>, +starknet::Store<T>,
>(
    vec: StoragePath<Mutable<Vec<T>>, H>,
) -> Option<T> {
    let len_ptr = vec.as_ptr();
    let vec_len: u64 = len_ptr.read();
    if vec_len == 0 {
        return None;
    }
    let entry: StoragePath<Mutable<T>, H> = vec.update(vec_len - 1);
    let last_element = entry.read();
    // Remove the element's data from the storage.
    let entry_ptr = entry.as_ptr();
    starknet::SyscallResultTrait::unwrap_syscall(
        starknet::Store::<T>::scrub(0, entry_ptr.__storage_pointer_address__, 0),
    );
    len_ptr.write(vec_len - 1);
    Some(last_element)
}

/// Indexing and iteration call the public vector traits so custom implementations work too.
pub(crate) trait VecAccess<T> {
    type Item;
    fn get(vec: T, index: u64) -> Option<Self::Item>;
    fn at(vec: T, index: u64) -> Self::Item;
}

pub(crate) impl VecIndexView<
    VecT, impl VecImpl: VecAccess<VecT>, +Copy<VecT>,
> of core::ops::IndexView<VecT, u64> {
    type Target = VecImpl::Item;
    fn index(self: @VecT, index: u64) -> Self::Target {
        VecImpl::at(*self, index)
    }
}

/// An iterator struct over a `Vec` in storage.
#[derive(Drop)]
pub struct VecIter<T, impl VecTraitImpl: VecAccess<T>> {
    vec: T,
    current_index: IntoIterator::<crate::ops::Range<u64>>::IntoIter,
}

impl VecIterator<T, impl VecTraitImpl: VecAccess<T>, +Drop<T>, +Copy<T>> of Iterator<VecIter<T>> {
    type Item = VecTraitImpl::Item;
    fn next(ref self: VecIter<T>) -> Option<Self::Item> {
        VecTraitImpl::get(self.vec, self.current_index.next()?)
    }
}

pub(crate) impl VecIntoIterRange<
    T, H, +VecInfo<T>, +Copy<H>, +Drop<H>, impl VecTraitImpl: VecAccess<StoragePath<T, H>>,
> of IntoIterRange<StoragePath<T, H>> {
    type IntoIter = VecIter<StoragePath<T, H>, VecTraitImpl>;
    #[inline]
    fn into_iter_range(self: StoragePath<T, H>, range: Range<u64>) -> Self::IntoIter {
        VecIter { current_index: range.into_iter(), vec: self }
    }
    #[inline]
    fn into_iter_full_range(self: StoragePath<T, H>) -> Self::IntoIter {
        self.into_iter_range(0..core::num::traits::Bounded::MAX)
    }
}

impl PathableVecIntoIterRange<
    T,
    +Destruct<T>,
    impl PathImpl: PathOf<T>,
    +Copy<PathImpl::Path>,
    +Drop<PathImpl::Path>,
    impl VecTraitImpl: VecAccess<PathImpl::Path>,
> of IntoIterRange<T> {
    type IntoIter = VecIter<PathImpl::Path, VecTraitImpl>;
    #[inline]
    fn into_iter_range(self: T, range: Range<u64>) -> Self::IntoIter {
        VecIter { current_index: range.into_iter(), vec: self.path() }
    }
    #[inline]
    fn into_iter_full_range(self: T) -> Self::IntoIter {
        self.into_iter_range(0..core::num::traits::Bounded::MAX)
    }
}

/// Implementation of `ValidStorageTypeTrait` for `Vec<T>`.
/// This ensures that Starknet storage vectors (`Vec<T>`) are valid storage types,
/// as long as the contained type `T` is itself a valid storage type (`ValidStorageTypeTrait<T>`).
/// This allows vectors to be stored in contract storage, provided that their elements
/// conform to the required storage constraints.
use starknet::storage::ValidStorageTypeTrait;
impl ValidStorageTypeVecTrait<T, +ValidStorageTypeTrait<T>> of ValidStorageTypeTrait<Vec<T>>;
