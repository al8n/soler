# Comparative Benchmark Corpus Licenses

Every fixture in this directory is either an unmodified MIT-licensed Solidity contract from an upstream open-source repository or a synthetic `MIT OR Apache-2.0` fixture written for `al8n/soler`. No GPL, AGPL, LGPL, or BUSL source files are included.

## Upstream MIT Fixtures

### OpenZeppelin Contracts

- **Repository:** `https://github.com/OpenZeppelin/openzeppelin-contracts`
- **Commit:** `2b7bc6f0a0e919d94291716647d6df32204ed40e`
- **License:** MIT
- **Files:**
  - `oz_erc20.sol` — `contracts/token/ERC20/ERC20.sol`
  - `oz_governor.sol` — `contracts/governance/Governor.sol`
  - `oz_math.sol` — `contracts/utils/math/Math.sol`

```text
The MIT License (MIT)

Copyright (c) 2016-2026 Zeppelin Group Ltd

Permission is hereby granted, free of charge, to any person obtaining
a copy of this software and associated documentation files (the
"Software"), to deal in the Software without restriction, including
without limitation the rights to use, copy, modify, merge, publish,
distribute, sublicense, and/or sell copies of the Software, and to
permit persons to whom the Software is furnished to do so, subject to
the following conditions:

The above copyright notice and this permission notice shall be included
in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS
OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
```

### Solady

- **Repository:** `https://github.com/Vectorized/solady`
- **Commit:** `213c210e269b143b8e5728ac823aa71dbad2719d`
- **License:** MIT
- **Files:**
  - `solady_erc20.sol` — `src/tokens/ERC20.sol`
  - `solady_fixed_point_math.sol` — `src/utils/FixedPointMathLib.sol`
  - `solady_safe_transfer.sol` — `src/utils/SafeTransferLib.sol`

```text
MIT License

Copyright (c) 2022-2026 Solady.

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

## Synthetic `al8n/soler` Fixtures

- **License:** `MIT OR Apache-2.0` (matching the workspace license)
- **Files:**
  - `stress_deep_nesting.sol`
  - `stress_large_contract.sol`
  - `stress_heavy_assembly.sol`
  - `stress_long_literals.sol`
  - `yul_erc20_transfer.yul`
  - `yul_large_dispatcher.yul`
  - `yul_deep_calls.yul`
