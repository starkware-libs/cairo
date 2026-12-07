/// An iterator that copies the elements of an underlying iterator over snapshots.
///
/// This `struct` is created by the [`copied`] method on [`Iterator`]. See its
/// documentation for more.
///
/// [`copied`]: Iterator::copied
/// [`Iterator`]: core::iter::Iterator
#[must_use]
#[derive(Drop, Clone)]
pub struct Copied<I> {
    iter: I,
}

pub fn copied_iterator<I>(iter: I) -> Copied<I> {
    Copied { iter }
}

impl CopiedIterator<I, T, impl TIter: Iterator<I>[Item: @T], +Copy<T>> of Iterator<Copied<I>> {
    type Item = T;

    #[inline]
    fn next(ref self: Copied<I>) -> Option<T> {
        match self.iter.next() {
            Some(x) => Some(*x),
            None => None,
        }
    }
}
