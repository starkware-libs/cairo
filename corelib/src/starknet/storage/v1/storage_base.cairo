use super::{FlattenedStorage, Mutable};

/// A trait for creating the struct containing the `StorageBase` or `FlattenedStorage` of all the
/// members of a contract state.
pub trait StorageTrait<T> {
    /// The type of the struct containing the `StorageBase` or `FlattenedStorage` of all the members
    /// of the type `T`.
    type BaseType;
    /// Creates a struct containing the `StorageBase` or `FlattenedStorage` of all the members of a
    /// contract state. Should be called from the `deref` method of the contract state.
    fn storage(self: FlattenedStorage<T>) -> Self::BaseType;
}

/// A trait for creating the struct containing the mutable `StorageBase` or `FlattenedStorage` of
/// all the members of a contract state.
pub trait StorageTraitMut<T> {
    /// The type of the struct containing the mutable `StorageBase` or `FlattenedStorage` of all the
    /// members of the type `T`.
    type BaseType;
    /// Creates a struct containing a mutable version of the `StorageBase` or `FlattenedStorage` of
    /// all the members of a contract state. Should be called from the `deref` method of the
    /// contract state.
    fn storage_mut(self: FlattenedStorage<Mutable<T>>) -> Self::BaseType;
}
