use super::{Mutable, path};

mod map;
pub use map::StoragePathEntry;

mod storage_base;
pub use storage_base::{StorageTrait, StorageTraitMut};

mod storage_node;
pub use storage_node::{StorageNode, StorageNodeMut};
pub use super::path::{StorageNodeDeref, StorageNodeMutDeref};

mod vec;
pub use vec::{MutableVecTrait, VecIter, VecTrait};
pub(crate) use vec::{ReadVec, WriteVec};

/// The hash state of a storage path.
pub(crate) type StoragePathHashState = core::pedersen::HashState;

pub(crate) impl PedersenStoragePathHash of path::StoragePathHash<StoragePathHashState> {
    fn from_selector(selector: felt252) -> StoragePathHashState {
        core::pedersen::PedersenTrait::new(selector)
    }
}

/// A type that represents a flattened storage, i.e. a storage object which does not have any effect
/// on the path taken into consideration when computing the address of the storage object.
pub type FlattenedStorage<T> = path::FlattenedStorage<T, StoragePathHashState>;

/// A struct for holding an address to initialize a storage path with. The members (not direct
/// members, but accessible using `deref`) of a contract state are either `StorageBase` or
/// `FlattenedStorage` instances, with the generic type representing the type of the stored member.
pub type StorageBase<T> = path::StorageBase<T, StoragePathHashState>;

/// An intermediate struct to store a hash state, in order to be able to hash multiple values and
/// get the final address.
/// Storage path should have two interfaces, if `T` is storable then it should implement
/// `StorageAsPointer` in order to be able to get the address of the storage path. Otherwise, if
/// `T` is not storable then it should implement some kind of updating trait, e.g.
/// `StoragePathEntry`.
pub type StoragePath<T> = path::StoragePath<T, StoragePathHashState>;

/// A struct for delaying the creation of a storage path, used for lazy evaluation in storage nodes.
pub type PendingStoragePath<T> = path::PendingStoragePath<T, StoragePathHashState>;

/// Trait for creating a new `StoragePath` from a storage member.
pub trait StorageAsPath<TMemberState> {
    type Value;
    fn as_path(self: @TMemberState) -> StoragePath<Self::Value>;
}

pub(crate) impl PedersenPath<T, impl PathImpl: StorageAsPath<T>> of path::PathOf<T> {
    type Path = StoragePath<PathImpl::Value>;
    fn path(self: @T) -> Self::Path {
        self.as_path()
    }
}

impl StorageBaseAsPath<T> of StorageAsPath<StorageBase<T>> {
    type Value = T;
    fn as_path(self: @StorageBase<T>) -> StoragePath<T> {
        path::resolve_base(self)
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
