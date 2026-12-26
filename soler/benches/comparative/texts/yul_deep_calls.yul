// SPDX-License-Identifier: MIT OR Apache-2.0
// Nested standalone Yul expression and block stress fixture for al8n/soler.
{
    let x := calldataload(0)
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    x := xor(x, or(sub(mul(xor(add(and(or(sub(mul(xor(add(x, 1), 1), 2), 3), 4), 5), 6), 7), 8), 9), 10))
    if gt(x, 0) {
        x := add(x, 1)
        if gt(x, 1) {
            x := add(x, 2)
            if gt(x, 2) {
                x := add(x, 3)
                if gt(x, 3) {
                    x := add(x, 4)
                    if gt(x, 4) {
                        x := add(x, 5)
                        if gt(x, 5) {
                            x := add(x, 6)
                            if gt(x, 6) {
                                x := add(x, 7)
                                if gt(x, 7) {
                                    x := add(x, 8)
                                    if gt(x, 8) {
                                        x := add(x, 9)
                                        if gt(x, 9) {
                                            x := add(x, 10)
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    mstore(0x00, x)
    return(0x00, 0x20)
}
