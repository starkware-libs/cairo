//! Storage-related types and traits for Cairo contracts.
//!
//! This module implements the storage system for Starknet contracts, providing high-level
//! abstractions for persistent data storage. It offers a type-safe interface for reading and
//! writing to Starknet storage through the [`StoragePointerReadAccess`] and
//! [`StoragePointerWriteAccess`] traits, along with useful storage-only collection types like
//! [`Vec`] and [`Map`].
//!
//! [`Vec`]: starknet::storage::vec::Vec
//! [`Map`]: starknet::storage::map::Map
//!
//! # Overview
//!
//! The storage system in Starknet contracts is built on a key-value store where each storage slot
//! is identified by a 251-bit address. The storage system allows interactions with storage using
//! state variables, which are declared inside a `Storage` struct annotated with the `#[storage]`
//! attribute. This ensures type-safe storage access and simplifies the process of reading and
//! writing to storage.
//!
//! # Using the Storage System
//!
//! Storage is typically declared using the `#[storage]` attribute on a struct:
//!
//! ```
//! #[storage]
//! struct Storage {
//!     balance: u256,
//!     users: Map<ContractAddress, User>,
//!     nested_data: Map<ContractAddress, Map<ContractAddress, u8>>,
//!     collection: Vec<u8>,
//! }
//! ```
//!
//! Any type that implements the `Store` trait (or its optimized `StorePacked` variant) can be used
//! in storage.  This type can simply be derived using `#[derive(Store)]` - provided that all of the
//! members of the type also implement `Store`.
//!
//! ```
//! #[derive(Copy, Default, Drop, Store)]
//! struct User {
//!     name: felt252,
//!     age: u8,
//! }
//! ```
//!
//! Interaction with storage is made through a set of traits, depending on the type interacted
//! with:
//!
//! - [`StoragePointerReadAccess`] and [`StoragePointerWriteAccess`] allow for reading and writing
//! storable types.
//! - [`StorageMapReadAccess`] and [`StorageMapWriteAccess`] allow for reading and writing to
//! storage [`Map`]s.
//! - [`StoragePathEntry`] allows for accessing a specific entry in a [`Map`], and can be combined
//! with the `StoragePointer` traits to read and write in these entries.
//! - [`VecTrait`] and [`MutableVecTrait`] allow for interacting with storage [`Vec`]s.
//!
//! [`VecTrait`]: starknet::storage::vec::VecTrait
//! [`MutableVecTrait`]: starknet::storage::vec::MutableVecTrait
//! [`StorageMapReadAccess`]: starknet::storage::map::StorageMapReadAccess
//! [`StorageMapWriteAccess`]: starknet::storage::map::StorageMapWriteAccess
//! [`StoragePathEntry`]: starknet::storage::map::StoragePathEntry
//!
//! ## Examples
//!
//! ```
//! fn use_storage(self: @ContractState) {
//!     let address = 'address'.try_into().unwrap();
//!     // Reading values
//!     let balance = self.balance.read();
//!     // For a `Map`, use the `entry` method to access values at specific keys:
//!     let user = self.users.entry(address).read();
//!     // Accessing nested `Map`s requires chaining `entry` calls:
//!     let nested = self.nested_data.entry(address).entry(address).read();
//!     // Accessing a specific index in a `Vec` requires using the `index` method:
//!     let element = self.collection[index];
//!
//!     // Writing values
//!     self.balance.write(100);
//!     self.users.entry(address).write(Default::default());
//!     self.nested_data.entry(address).entry(address).write(10);
//!     self.collection[index].write(20);
//! }
//! ```
//!
//! # Storage Lifecycle
//!
//! When you access a storage variable, it goes through several transformations:
//!
//! 1. **FlattenedStorage**: The starting point is your contract's storage struct. Each member is
//!    represented either as a `StorageBase` or another `FlattenedStorage` (for `#[substorage(v0)]`
//!    or `#[flat]` members).
//!
//! 2. **StorageBase**: For simple variables, this holds the `sn_keccak` hash of the variable name,
//!    which becomes the storage address. For example:
//!    ```
//!    #[storage]
//!    struct Storage {
//!        balance: u128,  // Stored at sn_keccak('balance')
//!    }
//!    ```
//! 3. **StoragePath**: For complex types, a `StoragePath` represents an un-finalized path to a
//!     specific entry in storage. For example, a `StoragePath` for a `Map` can be updated with
//!     specific keys to point to a specific entry in the map.
//!
//! 4. **StoragePointer**: The final form, pointing to the actual storage location. For multi-slot
//!    values (like structs), values are stored sequentially from this address.
//!
//! # Storage Collections
//!
//! Cairo's memory collection types, like [`Felt252Dict`] and [`Array`], cannot be used in storage.
//! Consequently, any type that contains these types cannot be used in storage either.
//! Instead, Cairo has two storage-only collection types: [`Map`] and [`Vec`].
//!
//! Instead of storing these _memory_ collections directly, you will need to reflect them into
//! storage using the [`Map`] and [`Vec`] types.
//!
//! # Address Calculation
//!
//! Storage addresses are calculated deterministically:
//!
//! * For a single value variable, the address is the `sn_keccak` hash of the variable name's ASCII
//! encoding. `sn_keccak` is Starknet's version of the Keccak-256 hash function, with its output
//! truncated to 250 bits.
//!
//! * For variables composed of multiple values (tuples, structs, or enums), the base storage
//! address is also the `sn_keccak` hash of the variable name's ASCII encoding. The storage layout
//! then varies depending on the specific type. A struct will store its members as a sequence of
//! primitive types, while an enum will store its variant index, followed by the members of the
//! variant.
//!
//! * For variables within a storage node, the address is calculated using a chain of hashes that
//! represents the node structure. Given a member `m` within a storage variable `variable_name`,
//! the path is computed as `h(sn_keccak(variable_name), sn_keccak(m))`, where `h` is the Pedersen
//! hash. For nested storage nodes, this process repeats, creating a hash chain representing the
//! path to each leaf node. At the leaf node, the storage calculation follows the standard rules for
//! that variable type.
//!
//! * For [`Map`] or [`Vec`] variables, the address is calculated relative to the storage base
//! address (the `sn_keccak` hash of the variable name) combined with the mapping keys or vector
//! indices.
//! See their respective module documentation for more details.

mod map;
pub use map::{Map, StorageMapReadAccess, StorageMapWriteAccess, StoragePathEntry};

mod path;
pub use path::{PendingStoragePath, StorageNodeDeref, StorageNodeMutDeref, StoragePath};
use path::{StoragePathTrait, StoragePathUpdateTrait};

mod pointer;
pub use pointer::{
    StorableStoragePointerReadAccess, StorageAsPointer, StoragePointer, StoragePointer0Offset,
    StoragePointerReadAccess, StoragePointerWriteAccess, SubPointersDeref, SubPointersMutDeref,
};

mod storage_base;
pub use storage_base::{FlattenedStorage, StorageBase, StorageTrait, StorageTraitMut};

mod storage_node;
pub use storage_node::{StorageNode, StorageNodeMut};

mod sub_pointers;
pub use sub_pointers::{SubPointers, SubPointersForward, SubPointersMut, SubPointersMutForward};

mod types;
use types::MutableTrait;
pub use types::{Mutable, ValidStorageTypeTrait};

mod vec;
pub use vec::{MutableVecTrait, Vec, VecIter, VecTrait};
use vec::{PathableMutableVecIntoIterRange, PathableVecIntoIterRange};

/// The hash state of a storage path.
type StoragePathHashState = core::pedersen::HashState;

/// Trait for creating a new `StoragePath` from a storage member.
pub trait StorageAsPath<TMemberState> {
    type Value;
    fn as_path(self: @TMemberState) -> StoragePath<Self::Value>;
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

/// Trait for turning collection of values into an iterator over a specific range.
pub trait IntoIterRange<T> {
    type IntoIter;
    impl Iterator: Iterator<Self::IntoIter>;
    /// Creates an iterator over a range from a collection.
    fn into_iter_range(self: T, range: core::ops::Range<u64>) -> Self::IntoIter;
    /// Creates an iterator over the full range of a collection.
    fn into_iter_full_range(self: T) -> Self::IntoIter;
}
