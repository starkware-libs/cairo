use starknet::storage::path::StoragePathUpdateTrait;
use starknet::storage::vec::{MutableVecAsPointer, VecAsPointer};
use starknet::storage::{
    StorageAsPointer, StoragePointerReadAccess, StoragePointerWriteAccess, Vec, vec,
};
use super::{Mutable, StorageAsPath, StoragePath, StoragePathMutableConversion};

/// Provides read-only access to elements in a storage [`starknet::storage::Vec`].
///
/// This trait enables retrieving elements and checking the vector's length without
/// modifying the underlying storage.
pub trait VecTrait<T> {
    type ElementType;

    /// Returns a storage path to the element at the specified index, or `None` if out of bounds.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, VecTrait, StoragePointerReadAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn maybe_number(self: @ContractState, index: u64) -> Option<u256> {
    ///     self.numbers.get(index).map(|ptr| ptr.read())
    /// }
    /// ```
    fn get(self: T, index: u64) -> Option<StoragePath<Self::ElementType>>;

    /// Returns a storage path to access the element at the specified index.
    ///
    /// # Panics
    ///
    /// Panics if the index is out of bounds.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, VecTrait, StoragePointerReadAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn get_number(self: @ContractState, index: u64) -> u256 {
    ///     self.numbers.at(index).read()
    /// }
    /// ```
    fn at(self: T, index: u64) -> StoragePath<Self::ElementType>;

    /// Returns the number of elements in the vector.
    ///
    /// The length is stored at the vector's base storage address and is automatically
    /// updated when elements are appended.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, VecTrait};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn is_empty(self: @ContractState) -> bool {
    ///     self.numbers.len() == 0
    /// }
    /// ```
    fn len(self: T) -> u64;
}

/// Implement `VecTrait` for `StoragePath<Vec<T>>`.
impl VecImpl<T> of VecTrait<StoragePath<Vec<T>>> {
    type ElementType = T;

    fn get(self: StoragePath<Vec<T>>, index: u64) -> Option<StoragePath<T>> {
        vec::get(self, index)
    }

    fn at(self: StoragePath<Vec<T>>, index: u64) -> StoragePath<T> {
        vec::at(self, index)
    }

    fn len(self: StoragePath<Vec<T>>) -> u64 {
        self.as_ptr().read()
    }
}

/// Implement `VecTrait` for any type that implements `StorageAsPath` into a storage path
/// that implements `VecTrait`.
impl PathableVecImpl<
    T,
    +Drop<T>,
    impl PathImpl: StorageAsPath<T>,
    impl VecTraitImpl: VecTrait<StoragePath<PathImpl::Value>>,
> of VecTrait<T> {
    type ElementType = VecTraitImpl::ElementType;

    fn get(self: T, index: u64) -> Option<StoragePath<VecTraitImpl::ElementType>> {
        self.as_path().get(index)
    }

    fn at(self: T, index: u64) -> StoragePath<VecTraitImpl::ElementType> {
        self.as_path().at(index)
    }

    fn len(self: T) -> u64 {
        self.as_path().len()
    }
}

/// Provides mutable access to elements in a storage [`starknet::storage::Vec`].
///
/// This trait extends the read functionality with methods to append new elements
/// and modify existing ones.
pub trait MutableVecTrait<T> {
    type ElementType;

    /// Returns a mutable storage path to the element at the specified index, or `None` if out of
    /// bounds.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait, StoragePointerWriteAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn set_number(ref self: ContractState, index: u64, number: u256) -> bool {
    ///     if let Some(ptr) = self.numbers.get(index) {
    ///         ptr.write(number);
    ///         true
    ///     } else {
    ///         false
    ///     }
    /// }
    /// ```
    fn get(self: T, index: u64) -> Option<StoragePath<Mutable<Self::ElementType>>>;

    /// Returns a mutable storage path to the element at the specified index.
    ///
    /// # Panics
    ///
    /// Panics if the index is out of bounds.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait, StoragePointerWriteAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn set_number(ref self: ContractState, index: u64, number: u256) {
    ///     self.numbers.at(index).write(number);
    /// }
    /// ```
    fn at(self: T, index: u64) -> StoragePath<Mutable<Self::ElementType>>;

    /// Returns the number of elements in the vector.
    ///
    /// The length is stored at the vector's base storage address and is automatically
    /// updated when elements are appended.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn is_empty(self: @ContractState) -> bool {
    ///     self.numbers.len() == 0
    /// }
    /// ```
    fn len(self: T) -> u64;

    /// Returns a mutable storage path to write a new element at the end of the vector.
    ///
    /// This operation:
    /// 1. Increments the vector's length
    /// 2. Returns a storage path to write the new element
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait, StoragePointerWriteAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn push_number(ref self: ContractState, number: u256) {
    ///     self.numbers.append().write(number);
    /// }
    /// ```
    #[deprecated(
        feature: "starknet-storage-deprecation",
        note: "Use `starknet::storage::MutableVecTrait::push` or `starknet::storage::MutableVecTrait::allocate` instead.",
    )]
    fn append(self: T) -> StoragePath<Mutable<Self::ElementType>> {
        Self::allocate(self)
    }

    /// Allocates space for a new element at the end of the vector, returning a mutable storage path
    /// to write the element.
    ///
    /// This function is a replacement for the deprecated `append` function, which allowed
    /// appending new elements to a vector.
    /// Unlike `push`, which gets an object to write to the vector, `allocate` is specifically
    /// useful when you need to prepare space for elements of unknown or dynamic size (e.g.,
    /// appending another vector).
    ///
    /// # Use Case
    ///
    /// `allocate` is essential when pushing a vector into another vector, as the size of the
    /// nested vector is unknown at compile time. It allows the caller to allocate the required
    /// space first, then write the nested vector into the allocated space using `.write()`.
    ///
    /// This is necessary because pushing directly (e.g., `vec.push(nested_vec)`) is not supported
    /// due to `Vec` being only a storage abstraction.
    ///
    /// # Deprecation Note
    ///
    /// The `append` function is now deprecated. Use `allocate` to achieve the same functionality
    /// with improved clarity and flexibility.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait, StoragePointerWriteAccess};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<Vec<u256>>,
    /// }
    ///
    /// fn append_nested_vector(ref self: ContractState, elements: Array<u256>) {
    ///     // Allocate space for the nested vector in the outer vector.
    ///     let new_vec_storage_path = self.numbers.allocate();
    ///     for element in elements {
    ///         new_vec_storage_path.push(element)
    ///     }
    /// }
    /// ```
    fn allocate(self: T) -> StoragePath<Mutable<Self::ElementType>>;

    /// Pushes a new value onto the vector.
    ///
    /// This operation:
    /// 1. Increments the vector's length.
    /// 2. Writes the provided value to the new storage location at the end of the vector.
    ///
    /// # Note
    ///
    /// If you need to allocate storage without writing a value (e.g., when appending another
    /// vector), consider using [`allocate`] instead.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn push_number(ref self: ContractState, number: u256) {
    ///     self.numbers.push(number);
    /// }
    /// ```
    fn push<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: T, value: Self::ElementType,
    );

    /// Pops the last value off the vector.
    ///
    /// This operation:
    /// 1. Retrieves the value stored at the last position in the vector.
    /// 2. Decrements the vector's length.
    /// 3. Returns the retrieved value or `None` if the vector is empty.
    ///
    /// # Examples
    ///
    /// ```
    /// use starknet::storage::{Vec, MutableVecTrait};
    ///
    /// #[storage]
    /// struct Storage {
    ///     numbers: Vec<u256>,
    /// }
    ///
    /// fn pop_number(ref self: ContractState) -> Option<u256> {
    ///     self.numbers.pop()
    /// }
    /// ```
    fn pop<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: T,
    ) -> Option<Self::ElementType>;
}

/// Implement `MutableVecTrait` for `StoragePath<Mutable<Vec<T>>>`.
impl MutableVecImpl<T> of MutableVecTrait<StoragePath<Mutable<Vec<T>>>> {
    type ElementType = T;

    fn get(self: StoragePath<Mutable<Vec<T>>>, index: u64) -> Option<StoragePath<Mutable<T>>> {
        vec::get(self, index)
    }

    fn at(self: StoragePath<Mutable<Vec<T>>>, index: u64) -> StoragePath<Mutable<T>> {
        vec::at(self, index)
    }

    fn len(self: StoragePath<Mutable<Vec<T>>>) -> u64 {
        self.as_non_mut().len()
    }

    fn allocate(self: StoragePath<Mutable<Vec<T>>>) -> StoragePath<Mutable<T>> {
        let vec_len = self.len();
        self.as_ptr().write(vec_len + 1);
        self.update(vec_len)
    }

    fn push<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: StoragePath<Mutable<Vec<T>>>, value: Self::ElementType,
    ) {
        self.allocate().write(value);
    }

    fn pop<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: StoragePath<Mutable<Vec<T>>>,
    ) -> Option<Self::ElementType> {
        vec::pop(self)
    }
}

/// Implement `MutableVecTrait` for any type that implements StorageAsPath into a storage
/// path that implements MutableVecTrait.
impl PathableMutableVecImpl<
    T,
    +Drop<T>,
    impl PathImpl: StorageAsPath<T>,
    impl VecTraitImpl: MutableVecTrait<StoragePath<PathImpl::Value>>,
> of MutableVecTrait<T> {
    type ElementType = VecTraitImpl::ElementType;

    fn get(self: T, index: u64) -> Option<StoragePath<Mutable<VecTraitImpl::ElementType>>> {
        self.as_path().get(index)
    }

    fn at(self: T, index: u64) -> StoragePath<Mutable<VecTraitImpl::ElementType>> {
        self.as_path().at(index)
    }

    fn len(self: T) -> u64 {
        self.as_path().len()
    }

    fn allocate(self: T) -> StoragePath<Mutable<VecTraitImpl::ElementType>> {
        self.as_path().allocate()
    }

    fn push<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: T, value: Self::ElementType,
    ) {
        self.as_path().push(value)
    }

    fn pop<+Drop<Self::ElementType>, +starknet::Store<Self::ElementType>>(
        self: T,
    ) -> Option<Self::ElementType> {
        self.as_path().pop()
    }
}


/// An iterator over a `Vec` in storage.
pub type VecIter<T, impl VecTraitImpl: VecTrait<T>> = vec::VecIter<T, ReadVec<T, VecTraitImpl>>;

pub(crate) impl ReadVec<T, impl V: VecTrait<T>> of vec::VecAccess<T> {
    type Item = StoragePath<V::ElementType>;
    fn get(vec: T, index: u64) -> Option<Self::Item> {
        V::get(vec, index)
    }
    fn at(vec: T, index: u64) -> Self::Item {
        V::at(vec, index)
    }
}

pub(crate) impl WriteVec<T, impl V: MutableVecTrait<T>> of vec::VecAccess<T> {
    type Item = StoragePath<Mutable<V::ElementType>>;
    fn get(vec: T, index: u64) -> Option<Self::Item> {
        V::get(vec, index)
    }
    fn at(vec: T, index: u64) -> Self::Item {
        V::at(vec, index)
    }
}
