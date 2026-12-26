// SPDX-License-Identifier: MIT OR Apache-2.0
// Synthetic Solidity nesting and feature-coverage stress fixture for al8n/soler.
pragma solidity ^0.8.20;

library NestOps {
    function mix(uint256 a, uint256 b) internal pure returns (uint256) {
        return (a ^ b) + ((a & b) << 1);
    }
}

interface IExternalTarget {
    function ping(uint256 x) external returns (uint256);
}

contract DeepNestingStress {
    using NestOps for uint256;

    mapping(address => mapping(uint256 => mapping(bytes32 => mapping(uint64 => uint256)))) public deepMap;

    event Handled(uint256 indexed value, bytes reason);
    error BadInput(uint256 code);

    function nestedExpr(uint256 a, uint256 b, uint256 c) external pure returns (uint256) {
        uint256 acc = 0;
        acc ^= (a > 0 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 0));
        acc ^= (a > 1 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 1));
        acc ^= (a > 2 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 2));
        acc ^= (a > 3 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 3));
        acc ^= (a > 4 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 4));
        acc ^= (a > 5 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 5));
        acc ^= (a > 6 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 6));
        acc ^= (a > 7 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 7));
        acc ^= (a > 8 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 8));
        acc ^= (a > 9 ? (((((((((((((((((((((((((a.mix(b) + c) - (a + 1))) * (a + 2))) ^ (a + 3))) | (a + 4))) & (a + 5))) + (a + 6))) - (a + 7))) * (a + 8))) ^ (a + 9))) | (a + 10))) & (a + 11))) + (a + 12))) : (b + c + 9));
        return acc;
    }

    function nestedControl(uint256 x, uint256 y) external pure returns (uint256 r) {
        if (x > 0) {
            unchecked { r += x + y + 0; }
            if (x > 1) {
                unchecked { r += x + y + 1; }
                if (x > 2) {
                    unchecked { r += x + y + 2; }
                    if (x > 3) {
                        unchecked { r += x + y + 3; }
                        if (x > 4) {
                            unchecked { r += x + y + 4; }
                            if (x > 5) {
                                unchecked { r += x + y + 5; }
                                if (x > 6) {
                                    unchecked { r += x + y + 6; }
                                    if (x > 7) {
                                        unchecked { r += x + y + 7; }
                                        if (x > 8) {
                                            unchecked { r += x + y + 8; }
                                            if (x > 9) {
                                                unchecked { r += x + y + 9; }
                                                if (x > 10) {
                                                    unchecked { r += x + y + 10; }
                                                    if (x > 11) {
                                                        unchecked { r += x + y + 11; }
                                                    } else { r ^= 11; }
                                                } else { r ^= 10; }
                                            } else { r ^= 9; }
                                        } else { r ^= 8; }
                                    } else { r ^= 7; }
                                } else { r ^= 6; }
                            } else { r ^= 5; }
                        } else { r ^= 4; }
                    } else { r ^= 3; }
                } else { r ^= 2; }
            } else { r ^= 1; }
        } else { r ^= 0; }
    }

    function tryCatchPath(IExternalTarget target, uint256 x) external returns (uint256) {
        try target.ping(x) returns (uint256 res) {
            emit Handled(res, hex"00");
            return res;
        } catch Error(string memory reason) {
            emit Handled(1, bytes(reason));
            return 1;
        } catch Panic(uint256 code) {
            revert BadInput(code);
        } catch (bytes memory lowLevelData) {
            emit Handled(2, lowLevelData);
            return 2;
        }
    }
}
