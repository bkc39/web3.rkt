// SPDX-License-Identifier: Apache-2.0 OR MIT
pragma solidity ^0.8.24;

// A token whose allowances are set by signature (ERC-2612), for web3's
// examples and tests.  Not a complete ERC-20.
contract Permit {
    string public name;
    mapping(address => uint256) public balanceOf;
    mapping(address => mapping(address => uint256)) public allowance;
    mapping(address => uint256) public nonces;

    bytes32 private constant DOMAIN_TYPEHASH =
        keccak256("EIP712Domain(string name,string version,uint256 chainId,address verifyingContract)");
    bytes32 private constant PERMIT_TYPEHASH =
        keccak256("Permit(address owner,address spender,uint256 value,uint256 nonce,uint256 deadline)");

    event Transfer(address indexed from, address indexed to, uint256 value);
    event Approval(address indexed owner, address indexed spender, uint256 value);

    error ExpiredDeadline(uint256 deadline);
    error WrongSigner(address signer, address owner);
    error InsufficientAllowance(uint256 have, uint256 want);
    error InsufficientBalance(uint256 have, uint256 want);

    constructor(string memory name_, uint256 supply) {
        name = name_;
        balanceOf[msg.sender] = supply;
        emit Transfer(address(0), msg.sender, supply);
    }

    function DOMAIN_SEPARATOR() public view returns (bytes32) {
        return keccak256(
            abi.encode(DOMAIN_TYPEHASH, keccak256(bytes(name)), keccak256("1"), block.chainid, address(this))
        );
    }

    function permit(
        address owner,
        address spender,
        uint256 value,
        uint256 deadline,
        uint8 v,
        bytes32 r,
        bytes32 s
    ) external {
        if (block.timestamp > deadline) revert ExpiredDeadline(deadline);
        bytes32 message = keccak256(abi.encode(PERMIT_TYPEHASH, owner, spender, value, nonces[owner], deadline));
        bytes32 digest = keccak256(abi.encodePacked("\x19\x01", DOMAIN_SEPARATOR(), message));
        address signer = ecrecover(digest, v, r, s);
        if (signer == address(0) || signer != owner) revert WrongSigner(signer, owner);
        nonces[owner] += 1;
        allowance[owner][spender] = value;
        emit Approval(owner, spender, value);
    }

    function transferFrom(address from, address to, uint256 value) external returns (bool) {
        uint256 allowed = allowance[from][msg.sender];
        if (allowed < value) revert InsufficientAllowance(allowed, value);
        uint256 have = balanceOf[from];
        if (have < value) revert InsufficientBalance(have, value);
        allowance[from][msg.sender] = allowed - value;
        balanceOf[from] = have - value;
        balanceOf[to] += value;
        emit Transfer(from, to, value);
        return true;
    }
}
