// SPDX-License-Identifier: Apache-2.0 OR MIT
pragma solidity ^0.8.24;

// Structs with named fields, nested and in arrays, in the shapes of Uniswap's
// V3 quoter and V4 pool manager, for web3's tests.
contract Swap {
    struct QuoteExactInputSingleParams {
        address tokenIn;
        address tokenOut;
        uint256 amountIn;
        uint24 fee;
        uint160 sqrtPriceLimitX96;
    }

    struct PoolKey {
        address currency0;
        address currency1;
        uint24 fee;
        int24 tickSpacing;
        address hooks;
    }

    struct SwapParams {
        bool zeroForOne;
        int256 amountSpecified;
        uint160 sqrtPriceLimitX96;
    }

    struct Fill {
        PoolKey key;
        SwapParams params;
        string note;
    }

    uint32 public quotes;

    event Filled(PoolKey indexed key, Fill fill);

    error Refused(SwapParams params);

    function quoteExactInputSingle(QuoteExactInputSingleParams memory params)
        external
        returns (uint256 amountOut, uint160 sqrtPriceX96After, uint32 initializedTicksCrossed, uint256 gasEstimate)
    {
        quotes += 1;
        return (params.amountIn * (1e6 - params.fee) / 1e6, params.sqrtPriceLimitX96, quotes, 21000);
    }

    function swap(PoolKey memory key, SwapParams memory params, bytes memory hookData)
        external
        returns (Fill memory fill)
    {
        if (params.amountSpecified == 0) revert Refused(params);
        fill = Fill(key, params, string(hookData));
        emit Filled(key, fill);
    }

    function echo(Fill[] memory fills) external pure returns (Fill[] memory) {
        return fills;
    }
}
