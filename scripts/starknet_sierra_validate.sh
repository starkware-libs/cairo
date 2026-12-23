#!/bin/bash

export FULLNODE_URL="${1:?usage: $0 <fullnode-url> [n-blocks] (in CI, set the STARKNET_*_RPC_URL secrets)}"
export N_BLOCKS="${2:-1000}"

cargo run --bin starknet-sierra-upgrade-validate --profile=release -- --fullnode-url "$FULLNODE_URL" --last-n-blocks "$N_BLOCKS"
