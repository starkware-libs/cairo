#[feature("bounded-int-utils")]
use crate::internal::bounded_int::BoundedIntGuarantee;
use crate::num::traits::Split;

/// State for Blake2s hash.
type Blake2sState = Box<[u32; 8]>;

/// The input to the Blake2s compress function.
type Blake2sInput = Box<[u32; 16]>;

/// The input to the Blake2s compress function with guarantees.
type Blake2sInputGuarantee = Box<[BoundedIntGuarantee<0, 0xffffffff>; 16]>;


/// The blake2s compress function, which takes a state, a byte count, and a message, and returns a
/// new state.
/// `byte_count` should be the total number of bytes hashed after hashing the current `msg`.
///
/// Message packing specification:
/// Each `msg[i]` encodes bytes the input block's `4*i..4*i+4` bytes as a little endian `u32`.
/// The returned `Blake2sState` words are the encoded state in little endian representation.
pub extern fn blake2s_compress(
    state: Blake2sState, byte_count: u32, msg: Blake2sInput,
) -> Blake2sState nopanic;


/// A variant of `blake2s_compress` for the final block of the message.
///
/// The input `msg` must always be exactly 16 `u32` elements, padded with zeros if necessary,
/// regardless of the value of `byte_count`. Using any padding scheme other than zero-padding
/// will produce a different hash output.
///
/// Message packing specification:
/// Each `msg[i]` encodes bytes the input block's `4*i..4*i+4` bytes as a little endian `u32`.
/// Unused bytes in that word must be zero.
/// The returned `Blake2sState` words are the encoded state in little endian representation.
pub extern fn blake2s_finalize(
    state: Blake2sState, byte_count: u32, msg: Blake2sInput,
) -> Blake2sState nopanic;

/// Variant of `blake2s_compress` that accepts a message as guarantees.
/// The guarantees are consumed by this function.
pub extern fn blake2s_compress_guarantees(
    state: Blake2sState, byte_count: u32, msg: Blake2sInputGuarantee,
) -> Blake2sState nopanic;

/// Variant of `blake2s_finalize` that accepts a message as guarantees.
/// The guarantees are consumed by this function.
pub extern fn blake2s_finalize_guarantees(
    state: Blake2sState, byte_count: u32, msg: Blake2sInputGuarantee,
) -> Blake2sState nopanic;

/// The initial state of plain Blake2s-256: the Blake2s IV with its first word xored with
/// `0x01010020`, the first word of the parameter block of a 32-byte digest with no key, fanout 1
/// and depth 1. The rest of the parameter block is zero.
const BLAKE2S_256_INITIAL_STATE: [u32; 8] = [
    0x6A09E667 ^ 0x01010020, 0xBB67AE85, 0x3C6EF372, 0xA54FF53A, 0x510E527F, 0x9B05688C, 0x1F83D9AB,
    0x5BE0CD19,
];

/// Hashes `a` followed by `b` with Blake2s-256, encoding each as 32 little-endian bytes.
/// Returns the little-endian digest modulo the field prime.
pub(crate) fn blake2s_fixed_width_hash_pair(a: felt252, b: felt252) -> felt252 {
    let [a0, a1, a2, a3, a4, a5, a6, a7] = encode_felt252(a);
    let [b0, b1, b2, b3, b4, b5, b6, b7] = encode_felt252(b);
    let msg = BoxTrait::new([a0, a1, a2, a3, a4, a5, a6, a7, b0, b1, b2, b3, b4, b5, b6, b7]);
    fold_digest(blake2s_finalize(BoxTrait::new(BLAKE2S_256_INITIAL_STATE), 64, msg))
}

/// Reduces the little-endian digest modulo the field prime.
/// Each felt has 31 or 32 preimages. For uniform digests, the statistical distance from uniform
/// is about `2**-55`.
fn fold_digest(state: Blake2sState) -> felt252 {
    let [d0, d1, d2, d3, d4, d5, d6, d7] = state.unbox();
    let mut r: felt252 = d7.into();
    r = r * 0x100000000 + d6.into();
    r = r * 0x100000000 + d5.into();
    r = r * 0x100000000 + d4.into();
    r = r * 0x100000000 + d3.into();
    r = r * 0x100000000 + d2.into();
    r = r * 0x100000000 + d1.into();
    r = r * 0x100000000 + d0.into();
    r
}

/// Encodes a single `felt252` into its eight Blake2s `u32` words.
///
/// See [`blake2s_fixed_width_hash_pair`] for the encoding.
fn encode_felt252(f: felt252) -> [u32; 8] {
    let v: u256 = f.into();
    let (w7_w6, w5_w4) = v.high.split();
    let (w7, w6) = w7_w6.split();
    let (w5, w4) = w5_w4.split();
    let (w3_w2, w1_w0) = v.low.split();
    let (w3, w2) = w3_w2.split();
    let (w1, w0) = w1_w0.split();
    [w0, w1, w2, w3, w4, w5, w6, w7]
}
