"""Writes tests/vectors/fees.rktd: the fees web3.py gives a transaction, from the same answers,
and what it makes of the transaction dict of a contract's function and constructor.

From the repository's root, with the dev shell's anvil and the web3.py 7.16.0 of the nixpkgs that
flake.lock names:

    nix develop -c nix shell --impure --expr '
      with (builtins.getFlake (toString ./.)).inputs.nixpkgs.legacyPackages.${builtins.currentSystem};
      python3.withPackages (q: [ q.web3 ])
    ' -c python3 -I tests/generate-fee-vectors.py

A run that fails leaves the old file.  Its only node is an anvil it starts and stops.  The rows are

    (history name (reward ...) fee)
        w3.eth.max_priority_fee on a node without eth_maxPriorityFeePerGas, whose fee history has
        these rewards, one a block;
    (fill name has-method? strategy given fee-requests fees seen)
        what a signed send with the `given` fields carries, on a node whose base fee is 1 gwei, and
        the fee requests web3.py made for it.  `strategy` is none, rpc, or (price wei), or
        (price #f) for one that returns None; `seen` is the transaction it was given first, or #f;
    (anvil (tip ...) (reward ...) fees)
        the same on an anvil that has mined one transfer with each tip;
    (contract kind way name given made)
        what `way`, a method of the contract's pay(address,uint256) or of its constructor(uint256),
        makes of the dict `given`, on the node of the fill rows: the raw transaction sent
        (transact-signer), the object of the request sent (transact-address, call, estimate_gas),
        the dict returned (build_transaction), or the name of the exception raised;
    (estimate kind name block given made)
        the parameters of the eth_estimateGas that estimate_gas(given, block_identifier=block) of
        that function or constructor makes, or the name of the exception; `block` #f is one not
        given.

`fees` is (type gas-price) or (type priority-fee fee-cap).
"""
import json
import random
import socket
import subprocess
import time
import warnings
from pathlib import Path

import rlp
import web3
from web3 import HTTPProvider, Web3
from web3.exceptions import InvalidTransaction, TransactionTypeMismatch, Web3ValidationError
from web3.gas_strategies.rpc import rpc_gas_price_strategy
from web3.middleware import SignAndSendRawMiddlewareBuilder
from web3.providers.base import JSONBaseProvider

VECTORS = Path(__file__).resolve().parent / "vectors" / "fees.rktd"
KEY = "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"  # anvil's first
ALICE = "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
BOB = "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
GWEI = 10**9
NO_METHOD = {"error": {"code": -32601, "message": "Method not found"}}
TOKEN = "0x5FbDB2315678afecb367f032d93F642f64180aa3"
CONTRACT_ABI = [
    {"type": "function", "name": "pay", "stateMutability": "payable", "outputs": [],
     "inputs": [{"name": "to", "type": "address"}, {"name": "amount", "type": "uint256"}]},
    {"type": "constructor", "stateMutability": "payable",
     "inputs": [{"name": "amount", "type": "uint256"}]}]
FEE_METHODS = ("eth_maxPriorityFeePerGas", "eth_feeHistory", "eth_gasPrice")

warnings.filterwarnings("ignore", message="There was an issue with the method eth_maxPriorityFee")


def history(rewards):
    blocks = len(rewards)
    return {"oldestBlock": "0x1", "baseFeePerGas": [hex(GWEI)] * (blocks + 1),
            "gasUsedRatio": [0.5] * blocks, "reward": [[hex(r)] for r in rewards]}


def canned(rewards, has_method=False):
    block = {"number": "0x1", "baseFeePerGas": hex(GWEI), "gasLimit": "0x1c9c380"}
    answers = {"eth_chainId": "0x7a69", "eth_estimateGas": "0x5208",
               "eth_getTransactionCount": "0x0", "eth_getBlockByNumber": block,
               "eth_gasPrice": hex(2 * GWEI), "eth_feeHistory": history(rewards),
               "eth_sendRawTransaction": "0x" + "aa" * 32,
               "eth_sendTransaction": "0x" + "aa" * 32, "eth_call": "0x"}
    return answers | ({"eth_maxPriorityFeePerGas": hex(3 * GWEI)} if has_method else {})


class Canned(JSONBaseProvider):
    def __init__(self, answers):
        super().__init__()
        self.answers, self.calls = answers, []

    def make_request(self, method, params):
        self.calls.append((method, params))
        answer = {"result": self.answers[method]} if method in self.answers else NO_METHOD
        return {"jsonrpc": "2.0", "id": 1, **answer}


class Hiding(HTTPProvider):
    """An HTTP provider whose node seems to lack eth_maxPriorityFeePerGas."""

    calls = ()

    def make_request(self, method, params):
        self.calls = (*self.calls, (method, params))
        if method == "eth_maxPriorityFeePerGas":
            return {"jsonrpc": "2.0", "id": 1, **NO_METHOD}
        return super().make_request(method, params)


def raw_fees(raw):
    match raw[0]:
        case 2:
            return [2, *map(int.from_bytes, rlp.decode(raw[1:])[2:4])]
        case 1:
            return [1, int.from_bytes(rlp.decode(raw[1:])[2])]
        case _:
            return [0, int.from_bytes(rlp.decode(raw)[1])]


def sent_fees(provider, given, strategy=None):
    w3 = Web3(provider)
    w3.eth.set_gas_price_strategy(strategy)
    w3.middleware_onion.inject(SignAndSendRawMiddlewareBuilder.build(KEY), layer=0)
    w3.eth.send_transaction({"from": ALICE, "to": BOB, "value": 1, **given})
    [raw] = [params[0] for method, params in provider.calls if method == "eth_sendRawTransaction"]
    return raw_fees(bytes.fromhex(raw[2:]))


def scheme(v):
    match v:
        case None | False:
            return "#f"
        case True:
            return "#t"
        case int() | float():
            return str(v)
        case str():
            return json.dumps(v)
        case dict():
            return "#hasheq(" + " ".join(f"({k} . {scheme(x)})" for k, x in sorted(v.items())) + ")"
        case _:
            return "(" + " ".join(map(scheme, v)) + ")"


def history_rows():
    low, high, half = GWEI, GWEI * 3 // 2, GWEI * 6 // 5
    named = [("no blocks", []), ("one zero", [0]), ("all zeros", [0] * 10), ("one wei", [1]),
             ("a wei under the least", [low - 1]), ("the least", [low]),
             ("a wei over the least", [low + 1]), ("a wei under the most", [high - 1]),
             ("the most", [high]), ("a wei over the most", [high + 1]),
             ("the largest", [2**256 - 1] * 10), ("zeros are not counted", [0, half, 0, 0]),
             ("half a wei, to even below", [half, half + 1]),
             ("half a wei, to even above", [half + 1, half + 2]),
             ("a third of a wei", [half, half, half + 1]),
             ("two thirds of a wei", [half, half + 1, half + 1]),
             ("rounds up to the least", [low - 1, low]), ("low and high", [1, 5 * GWEI, 0])]
    prng = random.Random(85)
    drawn = [(f"drawn {i}", [prng.choice((0, 1, 1, 1)) * prng.randrange(2 * GWEI)
                             for _ in range(prng.randrange(1, 11))]) for i in range(60)]
    for name, rewards in named + drawn:
        fee = Web3(Canned(canned(rewards))).eth.max_priority_fee
        yield f"(history {scheme(name)} {scheme(rewards)} {fee})"


def fill_rows():
    rewards = [0, GWEI * 6 // 5, GWEI * 7 // 5]
    listed = {"accessList": [{"address": BOB, "storageKeys": []}]}
    tip, both = {"maxPriorityFeePerGas": 5}, {"maxPriorityFeePerGas": 5, "maxFeePerGas": 9}
    others = {"data": "0x01", "gas": 50000, "nonce": 9, "chainId": 31337}
    price = ("price", 123456789)
    rows = [("nothing", True, None, {}), ("nothing, no method", False, None, {}),
            ("a list, no method", False, None, listed), ("a tip, no method", False, None, tip),
            ("both, no method", False, None, both), ("a gas price", False, None, {"gasPrice": 7}),
            ("a price", True, price, {}), ("a price of 0", True, ("price", 0), {}),
            ("a price and a list", True, price, listed),
            ("a price, type 1", True, price, {"type": 1}),
            ("a price and a gas price", True, price, {"gasPrice": 7}),
            ("a price and other fields", True, price, others),
            ("the node's price", True, "rpc", {}), ("no price", True, ("price", None), {}),
            ("no price, no method", False, ("price", None), {})]
    for name, has_method, strategy, given in rows:
        seen = []

        def asked(w3, tx):
            seen.append(dict(tx))
            return rpc_gas_price_strategy(w3, tx) if strategy == "rpc" else strategy[1]

        provider = Canned(canned(rewards, has_method))
        fees = sent_fees(provider, given, strategy and asked)
        requests = [[method, *params] for method, params in provider.calls if method in FEE_METHODS]
        kind = {None: "none", "rpc": "rpc"}.get(strategy) or f"(price {scheme(strategy[1])})"
        yield (f"(fill {scheme(name)} {scheme(has_method)} {kind} {scheme(given)}\n"
               f"       {scheme(requests)} {scheme(fees)}\n"
               f"       {scheme(seen[0] if seen else None)})")


def contract_cases():
    listed = {"accessList": [{"address": BOB, "storageKeys": ["0x" + "01" * 32]}]}
    price, tip = {"gasPrice": 3 * GWEI}, {"maxPriorityFeePerGas": 5}
    cap, both = {"maxFeePerGas": 4 * GWEI}, {"maxPriorityFeePerGas": 5, "maxFeePerGas": 2 * GWEI}
    others = {"value": 7, "gas": 50000, "nonce": 9, "chainId": 31337}
    everywhere = {"nothing": {}, "a gas price": price, "both fees": both, "a nonce": {"nonce": 9},
                  "a chain id": {"chainId": 31337}, "another chain id": {"chainId": 1},
                  "a list": listed, "a list and a price": listed | price,
                  "type 1 and a price": {"type": 1} | price,
                  "type 1, a price and a list": {"type": 1} | price | listed,
                  "type 2": {"type": 2}, "type 2 and a list": {"type": 2} | listed,
                  "a gas limit": {"gas": 50000}, "a gas limit of 0": {"gas": 0},
                  "a value": {"value": 7}, "all of type 1's": {"type": 1} | others | price | listed,
                  "all of type 2's": {"type": 2} | others | both | listed}
    refused = {"a price and a fee cap": price | cap,
               "a fee cap below the tip": {"maxPriorityFeePerGas": 9, "maxFeePerGas": 5}}
    legacy, alone = {"type 0 and a price": {"type": 0} | price}, {"a tip": tip}
    return {"transact-signer": everywhere | refused | alone,
            "transact-address": everywhere | refused | legacy,
            "build_transaction": everywhere | legacy | alone | {"a fee cap": cap},
            "call": everywhere | legacy | alone | {"a fee cap": cap},
            "estimate_gas": everywhere | legacy | alone | {"a fee cap": cap}}


def plain(v):
    match v:
        case bytes():
            return "0x" + v.hex()
        case int():
            return hex(v)
        case dict():
            return {k: plain(x) for k, x in v.items()}
        case list() | tuple():
            return [plain(x) for x in v]
        case _:
            return v


def contract_method(w3, target):
    if target == "function":
        return w3.eth.contract(address=TOKEN, abi=CONTRACT_ABI).functions.pay(BOB, 7)
    return w3.eth.contract(abi=CONTRACT_ABI, bytecode="0x6080").constructor(7)


def made_by(target, way, given):
    provider = Canned(canned([], has_method=True))
    w3 = Web3(provider)
    if way == "transact-signer":
        w3.middleware_onion.inject(SignAndSendRawMiddlewareBuilder.build(KEY), layer=0)
    method = contract_method(w3, target)
    try:
        answer = getattr(method, way.partition("-")[0])({"from": ALICE, **given})
    except (InvalidTransaction, TransactionTypeMismatch, Web3ValidationError) as e:
        return type(e).__name__
    if way == "build_transaction":
        return plain({k: v for k, v in answer.items() if k != "to" or v})
    sent = {"transact-signer": "eth_sendRawTransaction", "transact-address": "eth_sendTransaction",
            "call": "eth_call", "estimate_gas": "eth_estimateGas"}[way]
    return plain([params[0] for method, params in provider.calls if method == sent][-1])


def contract_rows():
    for target in ("function", "constructor"):
        for way, cases in contract_cases().items():
            if target == "constructor" and way in ("call", "estimate_gas"):
                continue
            for name, given in cases.items():
                yield (f"(contract {target} {way} {scheme(name)} {scheme(given)}\n"
                       f"          {scheme(made_by(target, way, given))})")


def estimate_params(target, block, given):
    provider = Canned(canned([], has_method=True))
    try:
        contract_method(Web3(provider), target).estimate_gas({"from": ALICE, **given}, block)
    except Web3ValidationError as e:
        return type(e).__name__
    return plain([params for method, params in provider.calls if method == "eth_estimateGas"][-1])


def estimate_rows():
    cases = contract_cases()["estimate_gas"]
    for target in ("function", "constructor"):
        some = {name: cases[name] for name in ("nothing", "all of type 2's")}
        rows = [(None, name, given) for name, given in cases.items()]
        for block in ("latest", "pending", "earliest", "safe", "finalized", 0, 5):
            rows += [(block, name, given) for name, given in some.items()]
        for block, name, given in rows:
            yield (f"(estimate {target} {scheme(name)} {scheme(block)} {scheme(given)}\n"
                   f"          {scheme(estimate_params(target, block, given))})")


def on_anvil(use):
    with socket.socket() as free:
        free.bind(("127.0.0.1", 0))
        port = free.getsockname()[1]
    anvil = subprocess.Popen(["anvil", "--port", str(port), "--silent"])
    try:
        provider = Hiding(f"http://127.0.0.1:{port}", exception_retry_configuration=None)
        for _ in range(100):
            if Web3(provider).is_connected():
                break
            time.sleep(0.1)
        return use(provider)
    finally:
        anvil.terminate()
        anvil.wait()


def anvil_row(tips):
    def use(provider):
        w3 = Web3(provider)
        for tip in tips:
            w3.eth.wait_for_transaction_receipt(w3.eth.send_transaction(
                {"from": ALICE, "to": BOB, "gas": 21000, "maxPriorityFeePerGas": tip,
                 "maxFeePerGas": 5 * GWEI}))
        rewards = [row[0] for row in w3.eth.fee_history(10, "pending", [5.0])["reward"]]
        fees = sent_fees(provider, {})
        return f"(anvil {scheme(tips)} {scheme(rewards)} {scheme(fees)})"
    return on_anvil(use)


def rows():
    generator = "python3 -I tests/generate-fee-vectors.py"
    yield f'(source (web3 "{web3.__version__}") (generated-by "{generator}"))'
    yield from history_rows()
    yield from fill_rows()
    yield from contract_rows()
    yield from estimate_rows()
    yield anvil_row([])
    yield anvil_row([GWEI * 6 // 5, GWEI * 7 // 5, GWEI * 6 // 5 + 1])
    yield anvil_row([2 * GWEI] * 12)


VECTORS.write_text("\n".join([*rows()]) + "\n", encoding="utf-8")
