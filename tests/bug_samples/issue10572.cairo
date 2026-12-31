#[derive(Drop)]
struct Packet {
    tag: u32,
    payload: Array<u32>,
}

#[inline(never)]
fn peek(packet: @Packet) -> u32 {
    *packet.tag
}

#[inline(never)]
fn consume_packet(packet: Packet) -> u32 {
    packet.tag * 10 + packet.payload.len()
}

#[inline(never)]
fn consume_payload(payload: Array<u32>) -> u32 {
    payload.len()
}

#[inline(never)]
fn consume_in_branches(full: bool, whole: bool, tag: u32, payload: Array<u32>) -> u32 {
    if full {
        let packet = Packet { tag, payload };
        let seen = peek(@packet) * 100;
        if whole {
            seen + consume_packet(packet)
        } else {
            seen + consume_payload(packet.payload)
        }
    } else {
        let packet = Packet { tag, payload };
        packet.tag
    }
}

#[test]
fn test_non_copy_uses_in_branches() {
    assert_eq!(consume_in_branches(true, true, 7, array![1, 2, 3]), 773);
    assert_eq!(consume_in_branches(true, false, 7, array![1, 2, 3]), 703);
    assert_eq!(consume_in_branches(false, false, 7, array![1, 2, 3]), 7);
}
