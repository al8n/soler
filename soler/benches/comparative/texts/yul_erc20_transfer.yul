// SPDX-License-Identifier: MIT OR Apache-2.0
// Standalone Yul transfer routine fixture for al8n/soler.
{
    function require(cond) {
        if iszero(cond) { revert(0, 0) }
    }

    function slotOf(owner) -> s {
        mstore(0x00, owner)
        mstore(0x20, 0x01)
        s := keccak256(0x00, 0x40)
    }

    function transfer(from, to, amount) -> ok {
        require(iszero(iszero(to)))
        let fromSlot := slotOf(from)
        let fromBal := sload(fromSlot)
        require(iszero(lt(fromBal, amount)))
        sstore(fromSlot, sub(fromBal, amount))
        let toSlot := slotOf(to)
        sstore(toSlot, add(sload(toSlot), amount))
        mstore(0x00, amount)
        log3(0x00, 0x20, 0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef, from, to)
        ok := 1
    }

    let sel := shr(224, calldataload(0))
    switch sel
    case 0xa9059cbb {
        let to := calldataload(4)
        let amt := calldataload(36)
        let ok := transfer(caller(), to, amt)
        mstore(0x00, ok)
        return(0x00, 0x20)
    }
    case 0x70a08231 {
        let owner := calldataload(4)
        mstore(0x00, sload(slotOf(owner)))
        return(0x00, 0x20)
    }
    default {
        revert(0, 0)
    }
}
