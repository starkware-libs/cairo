use super::{
    FlattenedStorage, Mutable, PendingStoragePath, StorageBase, StoragePath, StoragePathTrait, path,
};

mod map;
pub use map::StoragePathEntry;

mod storage_base;
pub use storage_base::{StorageTrait, StorageTraitMut};

mod storage_node;
pub use storage_node::{StorageNode, StorageNodeMut};

mod vec;
pub use vec::{MutableVecTrait, VecTrait};

/// The hash state of a storage path.
pub(crate) type StoragePathHashState = core::pedersen::HashState;

/// Trait for creating a new `StoragePath` from a storage member.
pub trait StorageAsPath<TMemberState> {
    type Value;
    fn as_path(self: @TMemberState) -> StoragePath<Self::Value>;
}

impl StorageBaseAsPath<T> of StorageAsPath<StorageBase<T>> {
    type Value = T;
    fn as_path(self: @StorageBase<T>) -> StoragePath<T> {
        StoragePathTrait::new(self.__base_address__)
    }
}

/// An implementation of 'StorageAsPath' for `PendingStoragePath`.
impl PendingStoragePathAsPath<T> of StorageAsPath<PendingStoragePath<T>> {
    type Value = T;
    fn as_path(self: @PendingStoragePath<T>) -> StoragePath<T> {
        path::resolve_pending(self)
    }
}

/// A trait for creating a `PendingStoragePath` from a `StoragePath` hash state and a key.
pub trait PendingStoragePathTrait<T, S> {
    fn new(storage_path: @StoragePath<S>, pending_key: felt252) -> PendingStoragePath<T>;
}

impl PendingStoragePathImpl<T, S> of PendingStoragePathTrait<T, S> {
    fn new(storage_path: @StoragePath<S>, pending_key: felt252) -> PendingStoragePath<T> {
        path::pending(storage_path, pending_key)
    }
}

pub trait StoragePathMutableConversion<T> {
    /// Converts a `StoragePath<Mutable<T>>` to a `StoragePath<T>`. This is useful to expose
    /// functions implemented for `StoragePath<T>` on a `StoragePath<Mutable<T>>`.
    fn as_non_mut(self: StoragePath<Mutable<T>>) -> StoragePath<T>;
}

impl StoragePathAsNonMutImpl<T> of StoragePathMutableConversion<T> {
    fn as_non_mut(self: StoragePath<Mutable<T>>) -> StoragePath<T> {
        self.into()
    }
}
