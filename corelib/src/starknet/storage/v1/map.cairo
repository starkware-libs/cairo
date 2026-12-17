use starknet::storage::map::{MemberEntry, PathEntry};
use super::{StorageAsPath, StoragePath, StoragePathHashState};

/// Computes storage paths for accessing [`Map`] entries.
///
/// The storage path combines the variable's base path with the key's hash to create a unique
/// identifier for the storage slot. This path can then be used for subsequent read or write
/// operations, or advanced further by chaining the `entry` method.
///
/// # Examples
///
/// ```
/// use starknet::ContractAddress;
/// use starknet::storage::{Map, StoragePathEntry};
///
/// #[storage]
/// struct Storage {
///     balances: Map<ContractAddress, u256>,
/// }
///
/// // Get the storage path for the balance of a specific address
/// let balance_path = self.balances.entry(address);
/// ```
pub trait StoragePathEntry<C> {
    type Key;
    type Value;
    fn entry(self: C, key: Self::Key) -> StoragePath<Self::Value>;
}

impl StoragePathEntryImpl<
    T, impl Entry: PathEntry<T, StoragePathHashState>,
> of StoragePathEntry<T> {
    type Key = Entry::Key;
    type Value = Entry::Value;
    fn entry(self: T, key: Self::Key) -> StoragePath<Self::Value> {
        Entry::entry(self, key)
    }
}

impl MemberEntryImpl<
    T, impl P: StorageAsPath<T>, impl Entry: StoragePathEntry<StoragePath<P::Value>>,
> of MemberEntry<T, StoragePathHashState> {
    impl PathImpl = super::PedersenPath<T, P>;
    type Key = Entry::Key;
    type Value = Entry::Value;
    fn path_entry(self: StoragePath<P::Value>, key: Self::Key) -> StoragePath<Self::Value> {
        Entry::entry(self, key)
    }
}
