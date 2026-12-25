"""Writes tests/vectors/typed-data.rktd: typed data, as JSON, and the hashes eth-account gives it.

From the repository's root, with the dev shell's cast and the eth-account 0.13.7 of the nixpkgs
that flake.lock names:

    nix develop -c nix shell --impure --expr '
      with (builtins.getFlake (toString ./.)).inputs.nixpkgs.legacyPackages.${builtins.currentSystem};
      python3.withPackages (q: [ q.eth-account ])
    ' -c python3 -I tests/generate-typed-data-vectors.py

A run that fails leaves the old file.  Each row is

    (name (oracle ...) json type-string domain-separator struct-hash digest)

An oracle is one of
  encode_typed_data   eth-account's public function gives the digest;
  hash_struct         its internals do, since the public function refuses the document;
  cast                `cast wallet sign --data` signs that same digest.
"""
import contextlib
import json
import random
import subprocess
from pathlib import Path

import eth_account
from eth_account import Account
from eth_account._utils.encode_typed_data.encoding_and_hashing import encode_type, hash_struct
from eth_account.messages import encode_typed_data
from eth_utils import ValidationError, keccak, to_checksum_address

VECTORS = Path(__file__).resolve().parent / "vectors" / "typed-data.rktd"
KEY = "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"  # anvil's first
DOMAIN = [("name", "string"), ("version", "string"), ("chainId", "uint256"),
          ("verifyingContract", "address"), ("salt", "bytes32")]
DOMAIN_VALUES = {"name": "Ether Mail", "version": "1", "chainId": 1,
                 "verifyingContract": "0xCcCCccccCCCCcCCCCCCcCcCccCcCCCcCcccccccC",
                 "salt": "0x" + "5a" * 32}


def fields(pairs):
    return [{"name": n, "type": t} for n, t in pairs]


def document(types, primary, message, domain=("name", "version", "chainId", "verifyingContract")):
    return {"types": {"EIP712Domain": fields((n, t) for n, t in DOMAIN if n in domain),
                      **{name: fields(pairs) for name, pairs in types.items()}},
            "primaryType": primary,
            "domain": {n: DOMAIN_VALUES[n] for n, _ in DOMAIN if n in domain},
            "message": message}


def cast_signature(text):
    done = subprocess.run(["cast", "wallet", "sign", "--private-key", KEY, "--data", text],
                          capture_output=True, text=True)
    return done.stdout.strip() if done.returncode == 0 else None


def row(name, doc):
    types, primary = doc["types"], doc["primaryType"]
    separator = hash_struct("EIP712Domain", types, doc["domain"])
    body = hash_struct(primary, types, doc["message"])
    digest = keccak(b"\x19\x01" + separator + body)
    oracles = ["hash_struct"]
    try:
        signable = encode_typed_data(full_message=doc)
    except (ValueError, ValidationError):
        pass
    else:
        assert (bytes(signable.header), bytes(signable.body)) == (separator, body), name
        oracles = ["encode_typed_data"]
    text = json.dumps(doc, ensure_ascii=False)
    signature = cast_signature(text)
    if signature is not None:
        expected = "0x" + bytes(Account.unsafe_sign_hash(digest, KEY).signature).hex()
        assert signature == expected, name
        oracles.append("cast")
    quoted = [json.dumps(s, ensure_ascii=False)
              for s in (text, encode_type(primary, types), "0x" + separator.hex(),
                        "0x" + body.hex(), "0x" + digest.hex())]
    print(f"({json.dumps(name)} ({' '.join(oracles)}) {' '.join(quoted)})")


def value(rng, types, kind):
    if kind.endswith("]"):
        base, size = kind[:-1].rsplit("[", 1)
        return [value(rng, types, base) for _ in range(int(size) if size else rng.randrange(4))]
    if kind in types:
        return {n: value(rng, types, t) for n, t in types[kind]}
    if kind == "bool":
        return rng.random() < 0.5
    if kind == "address":
        address = "0x" + rng.randbytes(20).hex()
        return rng.choice([address, "0x" + address[2:].upper(), to_checksum_address(address)])
    if kind == "string":
        return "".join(rng.choice('ab Z09"\\\n\t{}éλ😀') for _ in range(rng.randrange(40)))
    if kind == "bytes":
        return "0x" + rng.randbytes(rng.choice([0, 1, 31, 32, 33, 70])).hex()
    if kind.startswith("bytes"):
        return "0x" + rng.randbytes(int(kind[5:])).hex()
    signed, bits = kind.startswith("int"), int(kind.lstrip("uint"))
    low, high = (-(2 ** (bits - 1)), 2 ** (bits - 1) - 1) if signed else (0, 2**bits - 1)
    n = rng.choice([low, high, 0, 1, rng.randint(low, high)])
    if n < 0:
        return n if n >= -(2**53) else str(n)
    return rng.choice([str(n), hex(n)] + ([n] if n < 2**53 else []))


def random_document(rng):
    atoms = (["bool", "address", "string", "bytes"]
             + [f"{s}int{b}" for s in ("", "u") for b in (8, 64, 128, 256)]
             + ["bytes1", "bytes4", "bytes31", "bytes32"])
    names = rng.sample(["A", "B", "Zed", "a", "Order", "Order2", "_x", "$y", "Person", "N:s"],
                       rng.randint(1, 4))
    types = {}
    for i, name in enumerate(names):  # a struct refers only to those before it, so none recurs
        choices = atoms + names[:i] * 4
        types[name] = [
            (f"f{k}", rng.choice(choices) + rng.choice(["", "", "", "[]", "[2]", "[][2]", "[1][]"]))
            for k in range(rng.randint(0 if i else 1, 5))]
    primary = names[-1]
    domain = [n for n, _ in DOMAIN if rng.random() < 0.5] or ["name"]
    return document(types, primary, value(rng, types, primary), domain)


PERSON = [("name", "string"), ("wallet", "address")]
MAIL = {"Person": PERSON, "Mail": [("from", "Person"), ("to", "Person"), ("contents", "string")]}
MESSAGE = {"from": {"name": "Cow", "wallet": "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826"},
           "to": {"name": "Bob", "wallet": "0xbBbBBBBbbBBBbbbBbbBbbbbBBbBbbbbBbBbbBBbB"},
           "contents": "Hello, Bob!"}
PERMIT = {"Permit": [("owner", "address"), ("spender", "address"), ("value", "uint256"),
                     ("nonce", "uint256"), ("deadline", "uint256")]}


def permit(deadline):
    doc = document(PERMIT, "Permit", {
        "owner": "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266",
        "spender": "0x70997970C51812dc3A010C7d01b50e0d17dc79C8",
        "value": 1000000, "nonce": 0, "deadline": deadline})
    doc["domain"] = {"name": "USD Coin", "version": "2", "chainId": 1,
                     "verifyingContract": "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"}
    return doc


def main():
    version = subprocess.run(["cast", "--version"], capture_output=True, text=True).stdout.split()[2]
    print(f'(source (eth-account "{eth_account.__version__}") (cast "{version}")'
          ' (generated-by "python3 -I tests/generate-typed-data-vectors.py"))')
    row("mail", document(MAIL, "Mail", MESSAGE))
    row("permit-number", permit(2**256 - 1))
    row("permit-decimal", permit(str(2**256 - 1)))
    row("permit-hex", permit(hex(2**256 - 1)))

    for mask in range(1, 32):
        domain = [n for i, (n, _) in enumerate(DOMAIN) if mask >> i & 1]
        row("domain-" + "-".join(domain), document(MAIL, "Mail", MESSAGE, domain))
    no_type = document(MAIL, "Mail", MESSAGE)
    row_types = no_type["types"].pop("EIP712Domain")
    # eth-account derives the domain's type; hash_struct needs it, so it is put back for the row
    assert encode_typed_data(full_message=no_type) == encode_typed_data(
        full_message=document(MAIL, "Mail", MESSAGE))
    assert row_types

    group = {**MAIL, "Group": [("name", "string"), ("members", "Person[]")],
             "Mail": [("from", "Person"), ("to", "Group[2]"), ("grid", "Person[][1]")]}
    cow, bob = MESSAGE["from"], MESSAGE["to"]
    row("arrays-of-structs", document(group, "Mail", {
        "from": cow, "to": [{"name": "a", "members": [cow, bob]}, {"name": "b", "members": []}],
        "grid": [[bob, cow, bob]]}))
    row("empty-struct", document({"Empty": [], "Holder": [("e", "Empty"), ("es", "Empty[]")]},
                                 "Holder", {"e": {}, "es": [{}, {}]}))
    tree = {"Node": [("value", "uint256"), ("kids", "Node[]")]}
    row("recursive-array", document(tree, "Node", {
        "value": 1, "kids": [{"value": 2, "kids": []}, {"value": 3, "kids": [
            {"value": 4, "kids": []}]}]}))
    chain = {"Node": [("value", "uint256"), ("next", "Node")]}
    row("recursive-null", document(chain, "Node",
                                   {"value": 1, "next": {"value": 2, "next": None}}))
    row("null-in-array", document({**MAIL, "Mail": [("to", "Person[]")]}, "Mail",
                                  {"to": [bob, None]}))
    mutual = {"X": [("ys", "Y[]")], "Y": [("n", "uint8"), ("xs", "X[]")]}
    row("mutual-recursion", document(mutual, "X", {"ys": [{"n": 1, "xs": [{"ys": []}]}]}))
    row("unused-struct", document({**MAIL, "Unused": [("a", "uint256")]}, "Mail", MESSAGE))
    row("primary-is-not-a-root", document(MAIL, "Person", cow))
    row("hyperliquid-name", document(
        {"HyperliquidTransaction:UsdSend": [("hyperliquidChain", "string"),
                                            ("destination", "string"), ("amount", "string"),
                                            ("time", "uint64")]},
        "HyperliquidTransaction:UsdSend",
        {"hyperliquidChain": "Mainnet", "destination": "0x5e9ee1089755c3435139848e47e6635505d5a13a",
         "amount": "1", "time": 1700000000000}))
    row("sorted-by-code-point", document(
        {"M": [("a", "a"), ("Z", "Z"), ("_", "_"), ("d", "$"), ("B2", "B2"), ("B10", "B10")],
         **{n: [("x", "uint8")] for n in ["a", "Z", "_", "$", "B2", "B10"]}},
        "M", {k: {"x": i} for i, k in enumerate(["a", "Z", "_", "d", "B2", "B10"])}))

    integers = {"T": [(f"{s}{b}", f"{s}int{b}[]") for s in ("", "u") for b in range(8, 257, 8)]}
    integers["T"] = [(f"f{n}", t) for n, t in integers["T"]]
    row("every-integer", document(integers, "T", {
        n: ([str(-(2 ** (int(n[1:]) - 1))), str(2 ** (int(n[1:]) - 1) - 1), "-1"]
            if n[1] != "u" else ["0", str(2 ** int(n[2:]) - 1)]) for n, _ in integers["T"]}))
    row("every-bytes", document({"T": [(f"b{n}", f"bytes{n}") for n in range(1, 33)]}, "T",
                                {f"b{n}": "0x" + bytes(range(n)).hex() for n in range(1, 33)}))
    rng = random.Random(712)
    for i in range(60):
        row(f"random-{i}", random_document(rng))


partial = VECTORS.with_name(VECTORS.name + ".partial")
try:
    with open(partial, "w", encoding="utf-8") as out, contextlib.redirect_stdout(out):
        main()
    partial.replace(VECTORS)
finally:
    partial.unlink(missing_ok=True)
