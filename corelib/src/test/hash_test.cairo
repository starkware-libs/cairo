use crate::blake::{
    blake2s_compress, blake2s_finalize, blake2s_finalize_guarantees, blake2s_fixed_width_hash_pair,
};
use crate::hash::{HashStateExTrait, HashStateTrait};
use crate::poseidon::PoseidonTrait;
use crate::test::test_utils::assert_eq;

#[test]
fn test_pedersen_hash() {
    assert_eq(
        @crate::pedersen::pedersen(1, 2),
        @2592987851775965742543459319508348457290966253241455514226127639100457844774,
        'Wrong hash value',
    );
}

#[test]
fn test_poseidon_hades_permutation() {
    let (s0, s1, s2) = crate::poseidon::hades_permutation(1, 2, 3);
    assert_eq(
        @s0,
        @442682200349489646213731521593476982257703159825582578145778919623645026501,
        'wrong s0',
    );
    assert_eq(
        @s1,
        @2233832504250924383748553933071188903279928981104663696710686541536735838182,
        'wrong s1',
    );
    assert_eq(
        @s2,
        @2512222140811166287287541003826449032093371832913959128171347018667852712082,
        'wrong s2',
    );
}

#[test]
fn test_poseidon_hash_span() {
    // Test odd number of inputs.
    assert_eq!(
        crate::poseidon::poseidon_hash_span([1, 2, 3].span()),
        0x2f0d8840bcf3bc629598d8a6cc80cb7c0d9e52d93dab244bbf9cd0dca0ad082,
    );

    // Test even number of inputs.
    assert_eq!(
        crate::poseidon::poseidon_hash_span([1, 2, 3, 4].span()),
        0x26e3ad8b876e02bc8a4fc43dad40a8f81a6384083cabffa190bcf40d512ae1d,
    );
}

#[derive(Hash)]
enum EnumForHash {
    First,
    Second: felt252,
    Third: (felt252, felt252),
}

#[derive(Hash)]
struct StructForHash {
    first: (),
    second: felt252,
    third: (felt252, felt252),
}

/// A field named `value` (not last) must not shadow the generated `update_state` parameter.
#[derive(Hash)]
struct StructWithValueFieldForHash {
    value: felt252,
    other: felt252,
}

#[test]
fn test_user_defined_hash() {
    assert_eq(
        @PoseidonTrait::new().update_with(EnumForHash::First).finalize(),
        @PoseidonTrait::new().update(0).finalize(),
        'Bad hash of EnumForHash::First',
    );
    assert_eq(
        @PoseidonTrait::new().update_with(EnumForHash::Second(5)).finalize(),
        @PoseidonTrait::new().update(1).update(5).finalize(),
        'Bad hash of EnumForHash::Second',
    );
    assert_eq(
        @PoseidonTrait::new().update_with(EnumForHash::Third((6, 8))).finalize(),
        @PoseidonTrait::new().update(2).update(6).update(8).finalize(),
        'Bad hash of EnumForHash::Third',
    );
    assert_eq(
        @PoseidonTrait::new()
            .update_with(StructForHash { first: (), second: 10, third: (6, 17) })
            .finalize(),
        @PoseidonTrait::new().update(10).update(6).update(17).finalize(),
        'Bad hash of StructForHash',
    );
    assert_eq(
        @PoseidonTrait::new()
            .update_with(StructWithValueFieldForHash { value: 10, other: 17 })
            .finalize(),
        @PoseidonTrait::new().update(10).update(17).finalize(),
        'Bad hash of value-field struct',
    );
}


#[test]
fn test_blake2s() {
    let state = BoxTrait::new([0_u32; 8]);
    let msg = BoxTrait::new([0_u32; 16]);
    let byte_count = 64_u32;
    assert_eq!(
        to_u256(blake2s_compress(state, byte_count, msg)),
        0x2ae416e8d875987d552ca6fd49f4c6a211f67aca29762fdd2323d9bc3babc315,
    );
    assert_eq!(
        to_u256(blake2s_finalize(state, byte_count, msg)),
        0x593a50789b4b8567eb33bbea06bec58d3d5532f8879cd2640c714de2e373f3e,
    );
}

#[test]
fn test_blake2s_with_abc() {
    // hashing `abc` as it is done in RFC 7693 Appendix B.
    // Initial state is the IV, with keylen 0 and output length 32.
    let state = BoxTrait::new(
        [
            0x6A09E667 ^ (0x01010000 ^ 0x20), 0xBB67AE85, 0x3C6EF372, 0xA54FF53A, 0x510E527F,
            0x9B05688C, 0x1F83D9AB, 0x5BE0CD19,
        ],
    );
    // Message `abc` padded with zeros.
    let msg = BoxTrait::new(['cba', 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(
        to_u256(blake2s_finalize(state, 3, msg)),
        0x508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982,
    );
}

#[test]
fn test_blake2s_split_and_guarantees() {
    // hashing `abc` as it is done in RFC 7693 Appendix B.
    // Initial state is the IV, with keylen 0 and output length 32.
    let state = BoxTrait::new(
        [
            0x6A09E667 ^ (0x01010000 ^ 0x20), 0xBB67AE85, 0x3C6EF372, 0xA54FF53A, 0x510E527F,
            0x9B05688C, 0x1F83D9AB, 0x5BE0CD19,
        ],
    );
    assert_eq!(
        to_u256(blake2s_finalize_guarantees(state, 3, msg::from_felt252s('cba', 0))),
        0x508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982,
    );
    assert_eq!(
        to_u256(
            blake2s_finalize_guarantees(
                state, 32, msg::from_felt252s('\x0543210zyxwvutsrqponmlkjihgfedcba', 0),
            ),
        ),
        0x39b7197928a66cd232d8c5b74d02215a21386228e772076eaf544395b5d32c03,
    );
}

#[test]
fn test_blake2s_fixed_width_hash_pair() {
    assert_eq!(
        blake2s_fixed_width_hash_pair(1, 2),
        0x741fa3a0a33fd98a49e45969eed3ca7654327fb60afb53b4c9649214a786606,
    );
    // The order of the two values matters.
    assert_eq!(
        blake2s_fixed_width_hash_pair(2, 1),
        0x36a95d8ea5e306da2d0ee0f37f1562f5ca304d20536661f71c07f464ac40dbe,
    );
    assert_eq!(
        blake2s_fixed_width_hash_pair(0, 0),
        0x354b48ae3566e46353fc5b89b95e488f61a54bcb609ef90b4424fd57cdb099a,
    );
    // The largest felts.
    assert_eq!(
        blake2s_fixed_width_hash_pair(-1, -2),
        0x3646c0675d70218714c8911b17a77b2a9f16380d9af7fa4f3c85d3830eb2a62,
    );
    assert_eq!(
        blake2s_fixed_width_hash_pair(-1, -1),
        0x79b3c366337fd985086d9f1f87ddda62b940efb1b619b67e9a0a93803c8de2d,
    );
    // A member selector (`sn_keccak("ERC20_name")`) and a small key: the first step of a storage
    // path.
    assert_eq!(
        blake2s_fixed_width_hash_pair(
            0x0341c1bdfd89f69748aa00b5742b03adbffd79b8e80cab5c50d91cd8c2a79be1, 5,
        ),
        0x485834d2a38848ff0d027b64cfd13f49dfc2f5a152f4b4489b4af6ee6625c,
    );
    // Values that straddle the top bit of a word.
    assert_eq!(
        blake2s_fixed_width_hash_pair(0x7fffffffffffffff, 0x8000000000000000),
        0x3609aa177761996933a34927fd3bcf6aef21d744e2d198801d668edda358a6f,
    );
    // The top bits of the last word (2**251 and 2**250).
    assert_eq!(
        blake2s_fixed_width_hash_pair(
            0x800000000000000000000000000000000000000000000000000000000000000,
            0x400000000000000000000000000000000000000000000000000000000000000,
        ),
        0x6c50affb2409e2fcb807fb969a892f85b83f0a6dbdccf412525a77c6e01c5f3,
    );
    // The extremes of the fold: the digest is below the prime (quotient 0), and the digest is
    // reduced by 31 times the prime (the largest quotient).
    assert_eq!(
        blake2s_fixed_width_hash_pair(10, 0),
        0x2a363d9b053a33e7fcc6d5c44ecc65f85fa6937c8a874884cfb94eba940d9f5,
    );
    assert_eq!(
        blake2s_fixed_width_hash_pair(13, 0),
        0x792c0115075f7b6181abc9b6c904c645597d71db3ed2563e9172db5ad519841,
    );
    // Values on either side of the boundary between the two `u128` halves of the encoding.
    assert_eq!(
        blake2s_fixed_width_hash_pair(
            0xffffffffffffffffffffffffffffffff, 0x100000000000000000000000000000000,
        ),
        0x1601b60fe15d084fed075e8dc416632bc232a2549b78b80251a14512a0c9018,
    );
}

fn to_u256(value: Box<[u32; 8]>) -> u256 {
    let mut result: u256 = 0;
    for word in value.unbox().span() {
        result *= 0x100000000;
        result += (0x1000000 * (*word % 0x100)).into();
        result += (0x10000 * (*word / 0x100 % 0x100)).into();
        result += (0x100 * (*word / 0x10000 % 0x100)).into();
        result += (*word / 0x1000000 % 0x100).into();
    }
    result
}

mod msg {
    #[feature("bounded-int-utils")]
    type U32Guarantee =
        core::internal::bounded_int::BoundedIntGuarantee<0, 0xffffffff>;
    pub extern fn u128_to_u32_guarantees(
        value: u128,
    ) -> (U32Guarantee, U32Guarantee, U32Guarantee, U32Guarantee) nopanic;

    pub fn from_felt252s(a: felt252, b: felt252) -> Box<[U32Guarantee; 16]> {
        let a: u256 = a.into();
        let b: u256 = b.into();
        let (a_w0, a_w1, a_w2, a_w3) = u128_to_u32_guarantees(a.low);
        let (a_w4, a_w5, a_w6, a_w7) = u128_to_u32_guarantees(a.high);
        let (b_w0, b_w1, b_w2, b_w3) = u128_to_u32_guarantees(b.low);
        let (b_w4, b_w5, b_w6, b_w7) = u128_to_u32_guarantees(b.high);
        BoxTrait::new(
            [
                a_w0, a_w1, a_w2, a_w3, a_w4, a_w5, a_w6, a_w7, b_w0, b_w1, b_w2, b_w3, b_w4, b_w5,
                b_w6, b_w7,
            ],
        )
    }
}
