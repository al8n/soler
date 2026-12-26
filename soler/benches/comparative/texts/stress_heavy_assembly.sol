// SPDX-License-Identifier: MIT OR Apache-2.0
// Synthetic heavy inline-assembly Solidity stress fixture for al8n/soler.
pragma solidity ^0.8.20;

library HeavyAssemblyStress {
    function kernel0(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix0(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix0(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel1(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix1(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix1(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel2(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix2(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix2(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel3(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix3(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix3(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel4(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix4(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix4(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel5(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix5(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix5(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel6(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix6(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix6(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel7(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix7(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix7(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel8(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix8(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix8(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel9(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix9(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix9(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel10(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix10(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix10(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel11(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix11(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix11(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel12(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix12(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix12(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel13(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix13(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix13(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel14(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix14(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix14(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel15(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix15(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix15(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel16(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix16(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix16(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel17(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix17(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix17(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel18(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix18(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix18(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel19(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix19(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix19(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel20(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix20(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix20(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel21(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix21(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix21(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel22(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix22(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix22(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel23(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix23(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix23(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel24(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix24(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix24(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel25(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix25(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix25(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel26(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix26(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix26(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel27(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix27(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix27(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel28(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix28(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix28(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel29(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix29(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix29(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel30(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix30(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix30(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel31(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix31(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix31(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel32(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix32(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix32(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel33(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix33(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix33(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel34(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix34(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix34(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

    function kernel35(uint256 x, uint256 y, bytes32 seed) internal pure returns (uint256 out) {
        assembly ("memory-safe") {
            function mix35(a, b) -> r1, r2 {
                r1 := xor(add(a, b), shl(3, a))
                r2 := addmod(r1, mul(b, 0x10001), 0xffffffffffffffff)
            }
            let acc := xor(x, seed)
            for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
                let u, v := mix35(acc, add(y, k))
                switch and(u, 3)
                case 0 { acc := add(u, v) }
                case 1 { acc := xor(u, shr(2, v)) }
                case 2 { acc := mul(or(u, 1), or(v, 1)) }
                default { acc := sub(u, v) }
            }
            mstore(0x00, acc)
            mstore(0x20, y)
            out := keccak256(0x00, 0x40)
        }
    }

}
