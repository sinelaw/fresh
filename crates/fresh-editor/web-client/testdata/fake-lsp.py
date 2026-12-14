#!/usr/bin/env python3
"""A language server for tests: it keeps the documents it is sent (ASCII
text: columns are characters) and answers from them, the same way every
time, and lets a test drive it through `workspace/executeCommand`:

  fake.apply [params]          ask the client to apply an edit
                               (`workspace/applyEdit`); answers the client's
                               answer
  fake.request [method, params] make any request of the client; answers its
                               answer
  fake.notify [method, params] send the client a notification
  fake.received [method]       the params of every notification of `method`
                               it was sent, in order
  fake.text [uri]              the document's text as it holds it
  fake.forget [uri]            drop the document, as a client that lost a
                               change leaves it: its copy is gone until the
                               client sends the whole text again

Its capabilities are the defaults below, with the JSON object given as its
first argument merged over them (a capability set to null is left out). A
second argument is how many seconds it stops reading its stdin for when it
is told a document was saved — which is how a test fills the client's queue
to it without racing anything.
"""

import json
import re
import sys
import time

CAPABILITIES = {
    "textDocumentSync": {"openClose": True, "change": 2, "save": True},
    "hoverProvider": True,
    "definitionProvider": True,
    "declarationProvider": True,
    "typeDefinitionProvider": True,
    "implementationProvider": True,
    "referencesProvider": True,
    "documentHighlightProvider": True,
    "renameProvider": {"prepareProvider": True},
    "completionProvider": {"resolveProvider": True, "triggerCharacters": ["."]},
    "codeActionProvider": {"resolveProvider": True},
    "documentFormattingProvider": True,
    "documentRangeFormattingProvider": True,
    "inlayHintProvider": True,
    "codeLensProvider": {"resolveProvider": True},
    "semanticTokensProvider": {"legend": {"tokenTypes": ["type", "variable"], "tokenModifiers": []},
                               "full": True},
    "diagnosticProvider": {"interFileDependencies": False, "workspaceDiagnostics": False},
    "executeCommandProvider": {
        "commands": ["fake.apply", "fake.request", "fake.notify", "fake.received", "fake.text",
                     "fake.forget"]
    },
}

docs = {}
received = []
# How many times inlay hints were asked for: their labels say it.
hints_asked = [0]
next_id = [1000]
out = sys.stdout.buffer
inp = sys.stdin.buffer


def send(msg):
    body = json.dumps(msg).encode()
    out.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
    out.flush()


def read():
    length = 0
    while True:
        line = inp.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        if line.lower().startswith(b"content-length:"):
            length = int(line.split(b":")[1])
    return json.loads(inp.read(length))


def call_client(method, params):
    """A request of the client: its answer, handling what comes meanwhile."""
    next_id[0] += 1
    rid = next_id[0]
    send({"jsonrpc": "2.0", "id": rid, "method": method, "params": params})
    while True:
        msg = read()
        if msg is None:
            sys.exit(0)
        if "method" not in msg and msg.get("id") == rid:
            return msg.get("result", msg.get("error"))
        handle(msg)


def offset(text, pos):
    lines = text.split("\n")
    line = min(pos["line"], len(lines) - 1)
    return sum(len(l) + 1 for l in lines[:line]) + min(pos["character"], len(lines[line]))


def position(text, off):
    before = text[:off]
    return {"line": before.count("\n"), "character": off - (before.rfind("\n") + 1)}


def rng(text, start, end):
    return {"start": position(text, start), "end": position(text, end)}


def word_at(text, pos):
    """The identifier at a position: its (start, end), or None."""
    off = offset(text, pos)
    for m in re.finditer(r"[A-Za-z_][A-Za-z0-9_]*", text):
        if m.start() <= off <= m.end():
            return m.start(), m.end()
    return None


def at(params):
    uri = params["textDocument"]["uri"]
    text = docs.get(uri, "")
    return uri, text, word_at(text, params["position"])


def first(uri, text, word, nth):
    """The `nth` occurrence of `word` (counting from 0) as a Location."""
    ms = list(re.finditer(r"\b%s\b" % re.escape(word), text))
    if len(ms) <= nth:
        return []
    m = ms[nth]
    return [{"uri": uri, "range": rng(text, m.start(), m.end())}]


def start_insert(text):
    return {"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
            "newText": text}


def answer(method, p):
    if method == "initialize":
        caps = dict(CAPABILITIES)
        if len(sys.argv) > 1:
            for k, v in json.loads(sys.argv[1]).items():
                if v is None:
                    caps.pop(k, None)
                else:
                    caps[k] = v
        return {"capabilities": caps, "serverInfo": {"name": "fake"}}
    if method == "shutdown":
        return None
    if method in ("textDocument/definition", "textDocument/declaration",
                  "textDocument/typeDefinition", "textDocument/implementation"):
        # Definition: the word's first occurrence; declaration its second,
        # type definition its third, implementation its last.
        uri, text, w = at(p)
        if w is None:
            return None
        word = text[w[0]:w[1]]
        nth = {"textDocument/definition": 0, "textDocument/declaration": 1,
               "textDocument/typeDefinition": 2, "textDocument/implementation": -1}[method]
        if nth == -1:
            nth = len(re.findall(r"\b%s\b" % re.escape(word), text)) - 1
        return first(uri, text, word, nth)
    if method == "textDocument/references":
        # Every occurrence of the word.
        uri, text, w = at(p)
        if w is None:
            return None
        word = text[w[0]:w[1]]
        return [{"uri": uri, "range": rng(text, m.start(), m.end())}
                for m in re.finditer(r"\b%s\b" % re.escape(word), text)]
    if method == "textDocument/documentHighlight":
        uri, text, w = at(p)
        if w is None:
            return None
        word = text[w[0]:w[1]]
        # Not in a comment line: a symbol, not a word.
        return [{"range": rng(text, m.start(), m.end()), "kind": 1}
                for m in re.finditer(r"\b%s\b" % re.escape(word), text)
                if not text[text.rfind("\n", 0, m.start()) + 1:].startswith("#")]
    if method == "textDocument/prepareRename":
        uri, text, w = at(p)
        if w is None or text[w[0]:w[1]] == "fixed":
            return None
        return {"range": rng(text, w[0], w[1]), "placeholder": text[w[0]:w[1]]}
    if method == "textDocument/rename":
        uri, text, w = at(p)
        if w is None:
            return None
        word = text[w[0]:w[1]]
        return {"changes": {uri: [{"range": rng(text, m.start(), m.end()), "newText": p["newName"]}
                                  for m in re.finditer(r"\b%s\b" % re.escape(word), text)]}}
    if method == "textDocument/completion":
        return {"isIncomplete": False, "items": [
            {"label": "alpha", "detail": "fake", "data": {"n": 1}},
            {"label": "beta", "data": {"n": 2}},
        ]}
    if method == "completionItem/resolve":
        # Resolved: documentation, and an import at the top of the file.
        item = dict(p)
        item["documentation"] = {"kind": "markdown", "value": "The %s item." % item["label"]}
        item["additionalTextEdits"] = [{"range": {"start": {"line": 0, "character": 0},
                                                  "end": {"line": 0, "character": 0}},
                                        "newText": "import %s\n" % item["label"]}]
        return item
    if method == "textDocument/codeAction":
        uri = p["textDocument"]["uri"]
        return [
            {"title": "Add a header", "kind": "quickfix", "data": {"uri": uri}},
            # A command that has the client ask for inlay hints again.
            {"title": "Refresh inlay hints", "kind": "source",
             "command": {"title": "refresh", "command": "fake.request",
                         "arguments": ["workspace/inlayHint/refresh"]}},
            # A command that edits the document and its folder's other.py
            # through `workspace/applyEdit`.
            {"title": "Run the header command", "kind": "source",
             "command": {"title": "header", "command": "fake.apply", "arguments": [
                 {"label": "Header", "edit": {"changes": {
                     uri: [start_insert("# command\n")],
                     uri.rsplit("/", 1)[0] + "/other.py": [start_insert("# from a command\n")],
                 }}}]}},
        ]
    if method == "codeAction/resolve":
        action = dict(p)
        uri = action["data"]["uri"]
        action["edit"] = {"changes": {uri: [{"range": {
            "start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
            "newText": "# header\n"}]}}
        return action
    if method == "textDocument/diagnostic":
        # A warning on every line that says "bad".
        text = docs.get(p["textDocument"]["uri"], "")
        lines = text.split("\n")
        return {"kind": "full", "items": [
            {"range": {"start": {"line": i, "character": l.index("bad")},
                       "end": {"line": i, "character": l.index("bad") + 3}},
             "severity": 2, "message": "bad on line %d" % (i + 1), "source": "fake"}
            for i, l in enumerate(lines) if "bad" in l]}
    if method == "textDocument/inlayHint":
        # A hint at the end of the first line of a file named hints*,
        # numbered by the asking.
        uri = p["textDocument"]["uri"]
        if not uri.rsplit("/", 1)[-1].startswith("hints"):
            return []
        hints_asked[0] += 1
        text = docs.get(uri, "")
        head = text.split("\n")[0]
        return [{"position": {"line": 0, "character": len(head)},
                 "label": " hint %d" % hints_asked[0]}]
    if method == "textDocument/codeLens":
        # In a file named lens*, above each `def NAME`: a lens that runs (it
        # adds a line at the top), and one filled in lazily.
        uri = p["textDocument"]["uri"]
        if not uri.rsplit("/", 1)[-1].startswith("lens"):
            return []
        text = docs.get(uri, "")
        out = []
        for m in re.finditer(r"^def (\w+)", text, re.M):
            r = rng(text, m.start(), m.end())
            out.append({"range": r, "command": {"title": "Run " + m.group(1), "command": "fake.apply",
                        "arguments": [{"label": "Run", "edit": {"changes": {uri: [start_insert("# ran %s\n" % m.group(1))]}}}]}})
            out.append({"range": r, "data": {"name": m.group(1)}})
        return out
    if method == "codeLens/resolve":
        lens = dict(p)
        lens["command"] = {"title": "%s: 1 reference" % lens["data"]["name"], "command": "fake.notify",
                           "arguments": ["window/logMessage", {"type": 4, "message": "ref"}]}
        return lens
    if method == "textDocument/semanticTokens/full":
        # In a file named tokens*, every "thing" is a type.
        uri = p["textDocument"]["uri"]
        if not uri.rsplit("/", 1)[-1].startswith("tokens"):
            return {"data": []}
        text = docs.get(uri, "")
        data, last = [], (0, 0)
        for m in re.finditer(r"\bthing\b", text):
            here = position(text, m.start())
            line, ch = here["line"], here["character"]
            data += [line - last[0], ch - last[1] if line == last[0] else ch, 5, 0, 0]
            last = (line, ch)
        return {"data": data}
    if method == "textDocument/formatting":
        uri = p["textDocument"]["uri"]
        text = docs.get(uri, "")
        return [{"range": rng(text, 0, len(text)), "newText": text.upper()}]
    if method == "textDocument/rangeFormatting":
        uri = p["textDocument"]["uri"]
        text = docs.get(uri, "")
        s, e = offset(text, p["range"]["start"]), offset(text, p["range"]["end"])
        return [{"range": rng(text, s, e), "newText": text[s:e].upper()}]
    if method == "workspace/executeCommand":
        args = p.get("arguments") or []
        cmd = p["command"]
        if cmd == "fake.apply":
            return call_client("workspace/applyEdit", args[0])
        if cmd == "fake.request":
            return call_client(args[0], args[1] if len(args) > 1 else None)
        if cmd == "fake.notify":
            send({"jsonrpc": "2.0", "method": args[0], "params": args[1]})
            return None
        if cmd == "fake.received":
            return [n["params"] for n in received if n["method"] == args[0]]
        if cmd == "fake.text":
            return docs.get(args[0])
        if cmd == "fake.forget":
            docs.pop(args[0], None)
            return None
    return None


def change(p):
    uri = p["textDocument"]["uri"]
    for c in p["contentChanges"]:
        text = docs.get(uri, "")
        if "range" in c:
            s, e = offset(text, c["range"]["start"]), offset(text, c["range"]["end"])
            docs[uri] = text[:s] + c["text"] + text[e:]
        else:
            docs[uri] = c["text"]


def handle(msg):
    method = msg.get("method")
    p = msg.get("params") or {}
    if "id" in msg and method is not None:
        send({"jsonrpc": "2.0", "id": msg["id"], "result": answer(method, p)})
        return
    if method is None:
        return
    received.append({"method": method, "params": p})
    if method == "exit":
        sys.exit(0)
    if method == "textDocument/didSave" and len(sys.argv) > 2:
        # Reads nothing meanwhile: the client's queue backs up behind this.
        time.sleep(float(sys.argv[2]))
    if method == "textDocument/didOpen":
        docs[p["textDocument"]["uri"]] = p["textDocument"]["text"]
    elif method == "textDocument/didChange":
        change(p)
    elif method == "textDocument/didClose":
        docs.pop(p["textDocument"]["uri"], None)


while True:
    m = read()
    if m is None:
        break
    handle(m)
