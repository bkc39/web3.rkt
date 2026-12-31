"""Writes tests/vectors/resends.rktd: how often web3.py's HTTP provider makes a send again after a
failure, how long it waits between, and what its caller gets (#129).

From the repository's root, in the shell the header of tests/generate-fee-vectors.py gives:

    python3 -I tests/generate-resend-vectors.py

Its only node is a server of its own on 127.0.0.1, and its waits are recorded, not waited.  The rows
are

    (resend name method (reply ...) tries (wait ...) outcome)

where the last reply answers every later attempt too.  A reply is `hash`, the transaction's hash;
(status code), an HTTP answer that is not JSON; (status code retry-after); (error message), a
JSON-RPC error; `reset`, the connection reset before an answer; or `silence`, none in time.  An
`outcome` is hash, (status code), (error message), reset or silence.
"""
import http.server
import json
import socket
import struct
import threading
from pathlib import Path
from unittest import mock

import requests
import web3
from web3 import HTTPProvider, Web3

VECTORS = Path(__file__).resolve().parent / "vectors" / "resends.rktd"
RAW, NODE = "eth_sendRawTransaction", "eth_sendTransaction"
HASH = "0x" + "ab" * 32
KNOWN = ("already known", "transaction already imported", "known transaction")

ROWS = [(f"{code}, then the hash", RAW, [["status", code], "hash"])
        for code in (400, 401, 404, 429, 500, 502, 503, 504)]
ROWS += [
    ("503 each time", RAW, [["status", 503]]),
    ("429 that asks for 3 s, then the hash", RAW, [["status", 429, 3], "hash"]),
    ("a reset connection, then the hash", RAW, ["reset", "hash"]),
    ("no answer in time, then the hash", RAW, ["silence", "hash"]),
    ("refused at once", RAW, [["error", "nonce too low"], "hash"]),
    ("known at once", RAW, [["error", "already known"], "hash"]),
    *((f"503, then {words}", RAW, [["status", 503], ["error", words]]) for words in KNOWN),
    ("503, then nonce too low", RAW, [["status", 503], ["error", "nonce too low"]]),
    ("the node signs, 503", NODE, [["status", 503], "hash"]),
    ("the node signs, no answer in time", NODE, ["silence", "hash"])]


class Node(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    replies, seen = [], 0
    over = threading.Event()

    def log_message(self, *_args):
        pass

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        reply = Node.replies[min(Node.seen, len(Node.replies) - 1)]
        Node.seen += 1
        code, headers, body = 200, {}, {"jsonrpc": "2.0", "id": request["id"]}
        match reply:
            case "reset":
                self.connection.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
                self.connection.close()
                self.close_connection = True
                return
            case "silence":
                Node.over.wait(30)
                self.close_connection = True
                return
            case "hash":
                body["result"] = HASH
            case ["error", message]:
                body["error"] = {"code": -32000, "message": message}
            case ["status", status, *after]:
                code, body = status, "busy"
                headers = {"Retry-After": str(after[0])} if after else {}
        data = json.dumps(body).encode()
        self.send_response(code)
        for name, value in {**headers, "Content-Length": str(len(data))}.items():
            self.send_header(name, value)
        self.end_headers()
        self.wfile.write(data)


def outcome(w3, method):
    try:
        if method == RAW:
            answer = Web3.to_hex(w3.eth.send_raw_transaction("0x02c0"))
        else:
            answer = w3.provider.make_request(method, [{}])["result"]
        assert answer == HASH, answer
        return "hash"
    except web3.exceptions.Web3RPCError as e:
        return ["error", e.rpc_response["error"]["message"]]
    except requests.HTTPError as e:
        return ["status", e.response.status_code]
    except requests.Timeout:
        return "silence"
    except requests.ConnectionError:
        return "reset"


def made(url, method, replies):
    Node.replies, Node.seen = replies, 0
    Node.over.clear()
    w3 = Web3(HTTPProvider(url, request_kwargs={"timeout": 0.5}))
    waits = []
    with mock.patch("web3.providers.rpc.rpc.time.sleep", waits.append):
        result = outcome(w3, method)
    Node.over.set()
    return [Node.seen, waits, result]


def scheme(v):
    match v:
        case ["error", message]:
            return f"(error {json.dumps(message)})"
        case list():
            return "(" + " ".join(map(scheme, v)) + ")"
        case _:
            return str(v)


def main():
    assert web3.__version__ == "7.16.0", web3.__version__
    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Node)
    server.daemon_threads = True
    threading.Thread(target=server.serve_forever, daemon=True).start()
    url = f"http://127.0.0.1:{server.server_port}"
    lines = ['(source (web3 "7.16.0") (generated-by "python3 -I tests/generate-resend-vectors.py"))']
    for name, method, replies in ROWS:
        tries, waits, result = made(url, method, replies)
        lines.append(f"(resend {json.dumps(name)} {method} {scheme(replies)}"
                     f" {tries} {scheme(waits)} {scheme(result)})")
    server.shutdown()
    VECTORS.write_text("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
