//! Core abstractions for contract storage management.
//!
//! This module provides the types and traits for handling contract storage internally
//! within the Cairo core library. Most developers should not need to implement these traits
//! directly, as they are primarily used by the storage system implementation.
//!
//! If you're writing a regular Starknet contract, you should use the high-level storage
//! traits and types, interacting with the members of the storage struct directly.

use core::hash::HashStateTrait;
use core::traits::Into;
use starknet::storage_access::{StorageBaseAddress, storage_base_address_from_felt252};
use super::v1::{PedersenPath, PedersenStoragePathHash, StorageNode, StorageNodeMut};
// Indexing and iteration look up impls in the module defining the path types.
use super::vec::{VecIndexView, VecIntoIterRange};
use super::{Mutable, MutableTrait, StorageAsPointer, StoragePointer0Offset, v1};

/// An intermediate struct to store a hash state, in order to be able to hash multiple values and
/// get the final address.
/// Storage path should have two interfaces, if `T` is storable then it should implement
/// `StorageAsPointer` in order to be able to get the address of the storage path. Otherwise, if
/// `T` is not storable then it should implement some kind of updating trait, e.g.
/// `StoragePathEntry`.
pub struct StoragePath<T, H> {
    __hash_state__: H,
}

impl StoragePathCopy<T, H, +Copy<H>> of core::traits::Copy<StoragePath<T, H>> {}
impl StoragePathDrop<T, H, +Drop<H>> of core::traits::Drop<StoragePath<T, H>> {}

/// This makes the storage node members directly accessible from a path to the parent struct.
pub impl StorageNodeDeref<T, +StorageNode<T>> of core::ops::Deref<v1::StoragePath<T>> {
    type Target = StorageNode::<T>::NodeType;
    fn deref(self: v1::StoragePath<T>) -> Self::Target {
        self.storage_node()
    }
}

/// This makes the storage node members directly accessible from a path to the parent struct.
pub impl StorageNodeMutDeref<
    T, +StorageNodeMut<T>,
> of core::ops::Deref<v1::StoragePath<Mutable<T>>> {
    type Target = StorageNodeMut::<T>::NodeType;
    fn deref(self: v1::StoragePath<Mutable<T>>) -> Self::Target {
        self.storage_node_mut()
    }
}

/// Trait for StoragePath operations.
pub(crate) trait StoragePathTrait<T, H> {
    fn finalize(self: StoragePath<T, H>) -> StorageBaseAddress;
}

impl StoragePathImpl<T, H, +HashStateTrait<H>[Output: felt252]> of StoragePathTrait<T, H> {
    fn finalize(self: StoragePath<T, H>) -> StorageBaseAddress {
        storage_base_address_from_felt252(self.__hash_state__.finalize())
    }
}

/// Trait for updating the hash state of a storage path with a given value. Also changes the generic
/// type of the storage path from `SourceType` to `TargetType`.
pub(crate) trait StoragePathUpdateTrait<SourceType, TargetType, Value, H> {
    fn update(self: StoragePath<SourceType, H>, value: Value) -> StoragePath<TargetType, H>;
}

impl StoragePathUpdateImpl<
    SourceType, TargetType, Value, H, +HashStateTrait<H>, impl HashImpl: core::hash::Hash<Value, H>,
> of StoragePathUpdateTrait<SourceType, TargetType, Value, H> {
    fn update(self: StoragePath<SourceType, H>, value: Value) -> StoragePath<TargetType, H> {
        StoragePath { __hash_state__: HashImpl::update_state(self.__hash_state__, value) }
    }
}

impl StoragePathSIntoStoragePathTImpl<
    SourceType, TargetType, H,
> of Into<StoragePath<SourceType, H>, StoragePath<TargetType, H>> {
    fn into(self: StoragePath<SourceType, H>) -> StoragePath<TargetType, H> {
        StoragePath { __hash_state__: self.__hash_state__ }
    }
}

/// An implementation of `StorageAsPointer` for any `StoragePath` with inner type that implements
/// `Store`.
impl StorableStoragePathAsPointer<
    T, H, +Copy<H>, +HashStateTrait<H>[Output: felt252], +starknet::Store<T>,
> of StorageAsPointer<StoragePath<T, H>> {
    type Value = T;
    fn as_ptr(self: @StoragePath<T, H>) -> StoragePointer0Offset<T> {
        StoragePointer0Offset { __storage_pointer_address__: (*self).finalize() }
    }
}

/// An implementation of `StorageAsPointer` for any `StoragePath` with inner type that implements
/// `Store`.
impl MutableStorableStoragePathAsPointer<
    T,
    H,
    +Copy<H>,
    +HashStateTrait<H>[Output: felt252],
    +MutableTrait<T>,
    +starknet::Store<MutableTrait::<T>::InnerType>,
> of StorageAsPointer<StoragePath<T, H>> {
    type Value = T;
    fn as_ptr(self: @StoragePath<T, H>) -> StoragePointer0Offset<T> {
        StoragePointer0Offset { __storage_pointer_address__: (*self).finalize() }
    }
}

/// Implement `Deref` for storage paths that implements `StorageAsPointer`.
impl StoragePathDeref<
    T, H, +Drop<H>, impl PointerImpl: StorageAsPointer<StoragePath<T, H>>,
> of core::ops::Deref<StoragePath<T, H>> {
    type Target = StoragePointer0Offset<PointerImpl::Value>;
    fn deref(self: StoragePath<T, H>) -> StoragePointer0Offset<PointerImpl::Value> {
        self.as_ptr()
    }
}

/// A storage node member whose selector is only hashed on access.
pub struct PendingStoragePath<T, H> {
    __hash_state__: H,
    __pending_key__: felt252,
}

impl PendingStoragePathDrop<T, H, +Drop<H>> of Drop<PendingStoragePath<T, H>> {}
impl PendingStoragePathCopy<T, H, +Copy<H>> of Copy<PendingStoragePath<T, H>> {}

pub(crate) fn pending<T, S, H, +Copy<H>>(
    path: @StoragePath<S, H>, key: felt252,
) -> PendingStoragePath<T, H> {
    PendingStoragePath { __hash_state__: path.__hash_state__, __pending_key__: key }
}

pub(crate) fn resolve_pending<T, H, +Copy<H>, +HashStateTrait<H>>(
    path: @PendingStoragePath<T, H>,
) -> StoragePath<T, H> {
    StoragePath {
        __hash_state__: HashStateTrait::update(path.__hash_state__, path.__pending_key__),
    }
}

/// Deref pending storage path into a storage path.
impl PendingStoragePathDeref<
    T, H, +Copy<H>, +Drop<H>, +HashStateTrait<H>,
> of core::ops::Deref<PendingStoragePath<T, H>> {
    type Target = StoragePath<T, H>;
    fn deref(self: PendingStoragePath<T, H>) -> Self::Target {
        resolve_pending(@self)
    }
}

/// Lets pointer and map access forward through the public `StorageAsPath` of either version.
pub(crate) trait PathOf<T> {
    type Path;
    fn path(self: @T) -> Self::Path;
}

/// The initial state of a path before it absorbs any keys.
pub(crate) trait StoragePathHash<H> {
    fn from_selector(selector: felt252) -> H;
}

/// The selector of a member. Its hash state is created only when the path is used.
pub struct StorageBase<T, H> {
    pub __base_address__: felt252,
}

impl StorageBaseDrop<T, H> of Drop<StorageBase<T, H>> {}
impl StorageBaseCopy<T, H> of Copy<StorageBase<T, H>> {}

pub(crate) fn resolve_base<T, H, +StoragePathHash<H>>(
    base: @StorageBase<T, H>,
) -> StoragePath<T, H> {
    StoragePath { __hash_state__: StoragePathHash::from_selector(base.__base_address__) }
}

impl StorageBaseDeref<T, H, +StoragePathHash<H>> of core::ops::Deref<StorageBase<T, H>> {
    type Target = StoragePath<T, H>;
    fn deref(self: StorageBase<T, H>) -> Self::Target {
        resolve_base(@self)
    }
}

/// A flattened member adds no key. H selects the member types returned by Deref.
pub struct FlattenedStorage<T, H> {}

impl FlattenedStorageDrop<T, H> of Drop<FlattenedStorage<T, H>> {}
impl FlattenedStorageCopy<T, H> of Copy<FlattenedStorage<T, H>> {}

/// Dereference a flattened storage into the storage object containing the members of the object.
impl FlattenedStorageDeref<
    T, impl StorageImpl: v1::StorageTrait<T>,
> of core::ops::Deref<v1::FlattenedStorage<T>> {
    type Target = StorageImpl::BaseType;
    fn deref(self: v1::FlattenedStorage<T>) -> Self::Target {
        StorageImpl::storage(self)
    }
}

/// Dereference a mutable flattened storage into the storage object containing a mutable version
/// of the members of the object.
impl MutableFlattenedStorageDeref<
    T, impl StorageImpl: v1::StorageTraitMut<T>,
> of core::ops::Deref<v1::FlattenedStorage<Mutable<T>>> {
    type Target = StorageImpl::BaseType;
    fn deref(self: v1::FlattenedStorage<Mutable<T>>) -> Self::Target {
        StorageImpl::storage_mut(self)
    }
}
