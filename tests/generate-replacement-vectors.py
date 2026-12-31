"""Writes tests/vectors/replacements.rktd: what web3.py's replace_transaction and modify_transaction
send in place of a pending transaction, or how they refuse (#43).

From the repository's root, in the shell the header of tests/generate-fee-vectors.py gives:

    python3 -I tests/generate-replacement-vectors.py

It talks to no node: the answers are canned, with a pending transaction's gasPrice as go-ethereum
gives it, its fee cap.  The rows are

    (pending name object)
        a signed transaction as a node gives it while it is pending;
    (replace name pending price given made)
        w3.eth.replace_transaction(hash, given);
    (modify name pending price given made)
        w3.eth.modify_transaction(hash, **given),

where `price` is what a gas price strategy gives, or #f with none set, and `made` is the object of
the eth_sendTransaction, or (refused exception message).
"""
import json
from pathlib import Path

import web3
from eth_account import Account
from web3 import Web3
from web3.providers.base import JSONBaseProvider

VECTORS = Path(__file__).resolve().parent / "vectors" / "replacements.rktd"
KEY = "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"  # anvil's first
ALICE = "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
BOB = "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
CAROL = "0x3C44CdDdB6a900fa2b585dd299e03d12FA4293BC"
GWEI = 10**9
SENT = "0x" + "aa" * 32
LISTED = [{"address": BOB, "storageKeys": ["0x" + "01" * 32]}]


class Canned(JSONBaseProvider):
    def __init__(self, pending):
        super().__init__()
        block = {"number": "0x1", "baseFeePerGas": hex(GWEI), "gasLimit": "0x1c9c380"}
        self.sent = []
        self.answers = {"eth_chainId": "0x7a69", "eth_estimateGas": "0x5208",
                        "eth_getBlockByNumber": block, "eth_maxPriorityFeePerGas": hex(GWEI),
                        "eth_getTransactionByHash": pending, "eth_sendTransaction": SENT}

    def make_request(self, method, params):
        if method == "eth_sendTransaction":
            self.sent.append(params[0])
        return {"jsonrpc": "2.0", "id": 1, "result": self.answers[method]}


def pending(fields, block=None):
    tx = {"chainId": 31337, "nonce": 7, "gas": 60000, "to": BOB, "value": 5, "data": "0x0102", **fields}
    signed = Account.sign_transaction(tx, KEY)
    cap = tx.get("maxFeePerGas", tx.get("gasPrice"))
    names = ("chainId", "nonce", "gas", "value", "maxFeePerGas", "maxPriorityFeePerGas")
    numbers = {k: hex(tx[k]) for k in names if k in tx}
    listed = {"accessList": tx["accessList"]} if "accessList" in tx else {}
    parity = {"yParity": hex(signed.v)} if tx.get("type") else {}
    return {"hash": Web3.to_hex(signed.hash), "from": ALICE.lower(), "to": BOB.lower(),
            "input": tx["data"], "type": hex(tx.get("type", 0)), "gasPrice": hex(cap),
            "blockHash": block and "0x" + "bb" * 32, "blockNumber": block and hex(block),
            "transactionIndex": block and "0x0", "v": hex(signed.v), "r": hex(signed.r),
            "s": hex(signed.s), **numbers, **listed, **parity}


PENDING = {
    "legacy": pending({"gasPrice": 10 * GWEI}),
    "odd": pending({"gasPrice": 1234567891}),
    "listed": pending({"type": 1, "gasPrice": 10 * GWEI, "accessList": LISTED}),
    "dynamic": pending({"type": 2, "maxFeePerGas": 10 * GWEI, "maxPriorityFeePerGas": GWEI,
                        "accessList": []}),
    "mined": pending({"gasPrice": 10 * GWEI}, block=12)}

UP, BOTH = {"gasPrice": 11 * GWEI}, {"maxFeePerGas": 12 * GWEI, "maxPriorityFeePerGas": 2 * GWEI}

ROWS = [
    ("replace", "legacy, no fee", "legacy", None, {"value": 6}),
    ("replace", "legacy, a fraction of a wei", "odd", None, {}),
    ("replace", "legacy, a strategy's higher price", "legacy", 20 * GWEI, {}),
    ("replace", "legacy, a strategy's lower price", "legacy", GWEI, {}),
    ("replace", "legacy, a price above", "legacy", None, UP),
    ("replace", "legacy, a price a wei above", "legacy", None, {"gasPrice": 10 * GWEI + 1}),
    ("replace", "legacy, the same price", "legacy", None, {"gasPrice": 10 * GWEI}),
    ("replace", "legacy, by both fees", "legacy", None, BOTH),
    ("replace", "legacy, its nonce", "legacy", None, {"nonce": 7}),
    ("replace", "legacy, another nonce", "legacy", None, {"nonce": 8, **UP}),
    ("replace", "legacy, with a list", "legacy", None, {"accessList": LISTED}),
    ("replace", "listed, no fee", "listed", None, {}),
    ("replace", "dynamic, no fee", "dynamic", None, {"value": 6}),
    ("replace", "dynamic, both fees", "dynamic", None, BOTH),
    ("replace", "dynamic, both fees too low", "dynamic", None,
     {"maxFeePerGas": GWEI, "maxPriorityFeePerGas": 1}),
    ("replace", "dynamic, a price above its cap", "dynamic", None, UP),
    ("replace", "dynamic, a price at its cap", "dynamic", None, {"gasPrice": 10 * GWEI}),
    ("replace", "mined", "mined", None, {}),
    ("replace", "another sender", "legacy", None, {"from": CAROL}),
    ("modify", "legacy, a price above", "legacy", None, UP),
    ("modify", "legacy, the same price", "legacy", None, {"gasPrice": 10 * GWEI}),
    ("modify", "legacy, no fee", "legacy", None, {"value": 6}),
    ("modify", "legacy, all but its fee", "legacy", None,
     {"to": CAROL, "value": 0, "data": "0x", "gas": 21000, **UP}),
    ("modify", "legacy, by both fees", "legacy", None, BOTH),
    ("modify", "legacy, another nonce", "legacy", None, {"nonce": 8, **UP}),
    ("modify", "legacy, made type 1", "legacy", None, {"type": 1, "accessList": LISTED, **UP}),
    ("modify", "listed, a price above", "listed", None, UP),
    ("modify", "dynamic, both fees", "dynamic", None, BOTH),
    ("modify", "dynamic, both fees and a value", "dynamic", None, {"value": 6, **BOTH}),
    ("modify", "dynamic, no fee", "dynamic", None, {"value": 6}),
    ("modify", "dynamic, a price", "dynamic", None, UP),
    ("modify", "mined", "mined", None, UP)]


def made(kind, name, price, given):
    node = Canned(PENDING[name])
    w3 = Web3(node)
    if price is not None:
        w3.eth.set_gas_price_strategy(lambda _w3, _tx: price)
    tx_hash = PENDING[name]["hash"]
    try:
        if kind == "replace":
            w3.eth.replace_transaction(tx_hash, {"from": ALICE, "to": BOB, **given})
        else:
            w3.eth.modify_transaction(tx_hash, **given)
    except web3.exceptions.Web3Exception as e:
        return ["refused", type(e).__name__, str(e)]
    [tx] = node.sent
    return tx


def scheme(v):
    match v:
        case None:
            return "null"
        case int():
            return str(v)
        case str():
            return json.dumps(v)
        case dict():
            return "#hasheq(" + " ".join(f"({k} . {scheme(x)})" for k, x in sorted(v.items())) + ")"
        case ["refused", *what]:
            return "(refused " + " ".join(map(scheme, what)) + ")"
        case _:
            return "(" + " ".join(map(scheme, v)) + ")"


def main():
    assert web3.__version__ == "7.16.0", web3.__version__
    lines = ['(source (web3 "7.16.0") (generated-by "python3 -I tests/generate-replacement-vectors.py"))']
    lines += [f"(pending {name}\n {scheme(tx)})" for name, tx in PENDING.items()]
    for kind, name, old, price, given in ROWS:
        lines.append(f"({kind} {scheme(name)} {old} {price or '#f'} {scheme(given)}\n"
                     f" {scheme(made(kind, old, price, given))})")
    VECTORS.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
