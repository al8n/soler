// SPDX-License-Identifier: MIT OR Apache-2.0
// Large standalone Yul dispatcher and helper fixture for al8n/soler.
{
    function handler0(x, y) -> r1, r2 {
        let acc := add(x, 1)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler1(x, y) -> r1, r2 {
        let acc := add(x, 8)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler2(x, y) -> r1, r2 {
        let acc := add(x, 15)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler3(x, y) -> r1, r2 {
        let acc := add(x, 22)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler4(x, y) -> r1, r2 {
        let acc := add(x, 29)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler5(x, y) -> r1, r2 {
        let acc := add(x, 36)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler6(x, y) -> r1, r2 {
        let acc := add(x, 43)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler7(x, y) -> r1, r2 {
        let acc := add(x, 50)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler8(x, y) -> r1, r2 {
        let acc := add(x, 57)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler9(x, y) -> r1, r2 {
        let acc := add(x, 64)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler10(x, y) -> r1, r2 {
        let acc := add(x, 71)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler11(x, y) -> r1, r2 {
        let acc := add(x, 78)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler12(x, y) -> r1, r2 {
        let acc := add(x, 85)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler13(x, y) -> r1, r2 {
        let acc := add(x, 92)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler14(x, y) -> r1, r2 {
        let acc := add(x, 99)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler15(x, y) -> r1, r2 {
        let acc := add(x, 106)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler16(x, y) -> r1, r2 {
        let acc := add(x, 113)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler17(x, y) -> r1, r2 {
        let acc := add(x, 120)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler18(x, y) -> r1, r2 {
        let acc := add(x, 127)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler19(x, y) -> r1, r2 {
        let acc := add(x, 134)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler20(x, y) -> r1, r2 {
        let acc := add(x, 141)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler21(x, y) -> r1, r2 {
        let acc := add(x, 148)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler22(x, y) -> r1, r2 {
        let acc := add(x, 155)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler23(x, y) -> r1, r2 {
        let acc := add(x, 162)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler24(x, y) -> r1, r2 {
        let acc := add(x, 169)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler25(x, y) -> r1, r2 {
        let acc := add(x, 176)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler26(x, y) -> r1, r2 {
        let acc := add(x, 183)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler27(x, y) -> r1, r2 {
        let acc := add(x, 190)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler28(x, y) -> r1, r2 {
        let acc := add(x, 197)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler29(x, y) -> r1, r2 {
        let acc := add(x, 204)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler30(x, y) -> r1, r2 {
        let acc := add(x, 211)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler31(x, y) -> r1, r2 {
        let acc := add(x, 218)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler32(x, y) -> r1, r2 {
        let acc := add(x, 225)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler33(x, y) -> r1, r2 {
        let acc := add(x, 232)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler34(x, y) -> r1, r2 {
        let acc := add(x, 239)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler35(x, y) -> r1, r2 {
        let acc := add(x, 246)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler36(x, y) -> r1, r2 {
        let acc := add(x, 253)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler37(x, y) -> r1, r2 {
        let acc := add(x, 260)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler38(x, y) -> r1, r2 {
        let acc := add(x, 267)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler39(x, y) -> r1, r2 {
        let acc := add(x, 274)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler40(x, y) -> r1, r2 {
        let acc := add(x, 281)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler41(x, y) -> r1, r2 {
        let acc := add(x, 288)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler42(x, y) -> r1, r2 {
        let acc := add(x, 295)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler43(x, y) -> r1, r2 {
        let acc := add(x, 302)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler44(x, y) -> r1, r2 {
        let acc := add(x, 309)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler45(x, y) -> r1, r2 {
        let acc := add(x, 316)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler46(x, y) -> r1, r2 {
        let acc := add(x, 323)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler47(x, y) -> r1, r2 {
        let acc := add(x, 330)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler48(x, y) -> r1, r2 {
        let acc := add(x, 337)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler49(x, y) -> r1, r2 {
        let acc := add(x, 344)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler50(x, y) -> r1, r2 {
        let acc := add(x, 351)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler51(x, y) -> r1, r2 {
        let acc := add(x, 358)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler52(x, y) -> r1, r2 {
        let acc := add(x, 365)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler53(x, y) -> r1, r2 {
        let acc := add(x, 372)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler54(x, y) -> r1, r2 {
        let acc := add(x, 379)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler55(x, y) -> r1, r2 {
        let acc := add(x, 386)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler56(x, y) -> r1, r2 {
        let acc := add(x, 393)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler57(x, y) -> r1, r2 {
        let acc := add(x, 400)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler58(x, y) -> r1, r2 {
        let acc := add(x, 407)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    function handler59(x, y) -> r1, r2 {
        let acc := add(x, 414)
        for { let k := 0 } lt(k, 8) { k := add(k, 1) } {
            if eq(and(acc, 1), 0) { acc := xor(acc, shl(2, y)) }
            acc := addmod(acc, mul(k, 0x101), 0xffffffff)
        }
        r1 := acc
        r2 := xor(acc, y)
    }
    let selector := shr(224, calldataload(0))
    switch selector
    case 0x10000000 {
        let a, b := handler0(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000001 {
        let a, b := handler1(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000002 {
        let a, b := handler2(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000003 {
        let a, b := handler3(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000004 {
        let a, b := handler4(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000005 {
        let a, b := handler5(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000006 {
        let a, b := handler6(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000007 {
        let a, b := handler7(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000008 {
        let a, b := handler8(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000009 {
        let a, b := handler9(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000a {
        let a, b := handler10(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000b {
        let a, b := handler11(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000c {
        let a, b := handler12(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000d {
        let a, b := handler13(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000e {
        let a, b := handler14(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000000f {
        let a, b := handler15(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000010 {
        let a, b := handler16(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000011 {
        let a, b := handler17(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000012 {
        let a, b := handler18(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000013 {
        let a, b := handler19(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000014 {
        let a, b := handler20(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000015 {
        let a, b := handler21(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000016 {
        let a, b := handler22(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000017 {
        let a, b := handler23(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000018 {
        let a, b := handler24(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000019 {
        let a, b := handler25(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001a {
        let a, b := handler26(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001b {
        let a, b := handler27(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001c {
        let a, b := handler28(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001d {
        let a, b := handler29(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001e {
        let a, b := handler30(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000001f {
        let a, b := handler31(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000020 {
        let a, b := handler32(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000021 {
        let a, b := handler33(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000022 {
        let a, b := handler34(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000023 {
        let a, b := handler35(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000024 {
        let a, b := handler36(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000025 {
        let a, b := handler37(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000026 {
        let a, b := handler38(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000027 {
        let a, b := handler39(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000028 {
        let a, b := handler40(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000029 {
        let a, b := handler41(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002a {
        let a, b := handler42(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002b {
        let a, b := handler43(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002c {
        let a, b := handler44(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002d {
        let a, b := handler45(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002e {
        let a, b := handler46(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000002f {
        let a, b := handler47(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000030 {
        let a, b := handler48(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000031 {
        let a, b := handler49(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000032 {
        let a, b := handler50(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000033 {
        let a, b := handler51(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000034 {
        let a, b := handler52(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000035 {
        let a, b := handler53(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000036 {
        let a, b := handler54(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000037 {
        let a, b := handler55(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000038 {
        let a, b := handler56(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x10000039 {
        let a, b := handler57(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000003a {
        let a, b := handler58(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    case 0x1000003b {
        let a, b := handler59(calldataload(4), calldataload(36))
        mstore(0x00, a)
        mstore(0x20, b)
        return(0x00, 0x40)
    }
    default { revert(0, 0) }
}
