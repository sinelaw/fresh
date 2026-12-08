#!/usr/bin/env python3
"""Docker API proxy that stands in for Docker Desktop's Windows path handling.

A Windows `docker.exe` (run under Wine) sends bind-mount sources as Windows
paths (`C:\\proj`). Docker Desktop's daemon translates those; a plain Linux
`dockerd` rejects them ("mount path must be absolute"). This proxy sits
between the two and rewrites drive-letter paths in `POST /containers/create`
bodies to the Linux path Wine maps that drive to
(`$WINEPREFIX/dosdevices/c:` -> `.../drive_c`). Everything else, hijacked
streams (`docker exec -it`, attach) included, passes through byte for byte.

    docker_desktop_proxy.py --listen 127.0.0.1:2376 \
        --upstream /var/run/docker.sock --wineprefix "$WINEPREFIX"

Point the Windows client at it with DOCKER_HOST=tcp://127.0.0.1:2376.

The listener has no authentication: anyone who can connect to it controls
the daemon, which is root on this machine. Run it only on a disposable
machine, and listen on loopback only.
"""

import argparse
import asyncio
import json
import os
import re
import sys

DRIVE_RE = re.compile(r"^([A-Za-z]):[\\/](.*)$", re.S)


def make_translator(wineprefix):
    def translate(path):
        if not isinstance(path, str):
            return path
        m = DRIVE_RE.match(path)
        if not m:
            return path
        drive = os.path.join(wineprefix, "dosdevices", m.group(1).lower() + ":")
        root = os.path.realpath(drive)
        rest = m.group(2).replace("\\", "/")
        return os.path.join(root, rest) if rest else root

    return translate


def rewrite_create(body, translate, log):
    try:
        doc = json.loads(body)
    except ValueError:
        return body
    host = doc.get("HostConfig") or {}
    for mount in host.get("Mounts") or []:
        if mount.get("Type") == "bind":
            new = translate(mount.get("Source"))
            if new != mount.get("Source"):
                log(f"mount {mount.get('Source')!r} -> {new!r}")
                mount["Source"] = new
    binds = []
    for bind in host.get("Binds") or []:
        # `C:\proj:/workspaces/proj[:ro]`: the drive colon is not a separator.
        m = re.match(r"^([A-Za-z]:[\\/][^:]*)(:.*)$", bind)
        if m:
            new = translate(m.group(1)) + m.group(2)
            log(f"bind {bind!r} -> {new!r}")
            bind = new
        binds.append(bind)
    if binds:
        host["Binds"] = binds
    return json.dumps(doc).encode()


async def read_head(reader):
    head = await reader.readuntil(b"\r\n\r\n")
    return head


async def pipe(reader, writer):
    try:
        while True:
            data = await reader.read(65536)
            if not data:
                break
            writer.write(data)
            await writer.drain()
    except (ConnectionError, asyncio.IncompleteReadError):
        pass
    finally:
        try:
            writer.write_eof()
        except (OSError, RuntimeError):
            pass


async def client_to_upstream(creader, uwriter, translate, log):
    """Forward requests one by one, rewriting container-create bodies."""
    try:
        while True:
            try:
                head = await read_head(creader)
            except asyncio.IncompleteReadError as e:
                if e.partial:
                    uwriter.write(e.partial)
                break
            lines = head.decode("latin-1").split("\r\n")
            request_line = lines[0]
            headers = {}
            for line in lines[1:]:
                if ":" in line:
                    k, v = line.split(":", 1)
                    headers[k.strip().lower()] = v.strip()
            method, path = request_line.split(" ")[:2]
            log(request_line)
            upgrade = "upgrade" in headers or headers.get("connection", "").lower() == "upgrade"
            if "chunked" in headers.get("transfer-encoding", "").lower():
                uwriter.write(head)
                # Pass chunks through unchanged.
                while True:
                    size_line = await creader.readuntil(b"\r\n")
                    uwriter.write(size_line)
                    size = int(size_line.split(b";")[0], 16)
                    if size == 0:
                        # trailers until blank line
                        while True:
                            t = await creader.readuntil(b"\r\n")
                            uwriter.write(t)
                            if t == b"\r\n":
                                break
                        break
                    uwriter.write(await creader.readexactly(size + 2))
                    await uwriter.drain()
            else:
                length = int(headers.get("content-length", "0"))
                body = await creader.readexactly(length) if length else b""
                if method == "POST" and re.search(r"/containers/create(\?|$)", path) and body:
                    new_body = rewrite_create(body, translate, log)
                    if new_body != body:
                        head = re.sub(
                            rb"(?im)^content-length:\s*\d+",
                            b"Content-Length: " + str(len(new_body)).encode(),
                            head,
                        )
                        body = new_body
                uwriter.write(head + body)
            await uwriter.drain()
            if upgrade:
                # Hijacked stream (exec/attach): raw from here on.
                await pipe(creader, uwriter)
                return
    except (ConnectionError, asyncio.IncompleteReadError):
        pass
    finally:
        try:
            uwriter.write_eof()
        except (OSError, RuntimeError):
            pass


async def handle(creader, cwriter, upstream, translate, log):
    ureader, uwriter = await asyncio.open_unix_connection(upstream)
    await asyncio.gather(
        client_to_upstream(creader, uwriter, translate, log),
        pipe(ureader, cwriter),
    )
    cwriter.close()
    uwriter.close()


async def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--listen", default="127.0.0.1:2376")
    ap.add_argument("--upstream", default="/var/run/docker.sock")
    ap.add_argument("--wineprefix", default=os.environ.get("WINEPREFIX"))
    ap.add_argument("--log", default=None)
    args = ap.parse_args()
    if not args.wineprefix:
        sys.exit("need --wineprefix or $WINEPREFIX")
    logf = open(args.log, "a", buffering=1) if args.log else sys.stderr

    def log(msg):
        print(msg, file=logf)

    translate = make_translator(args.wineprefix)
    host, port = args.listen.rsplit(":", 1)
    server = await asyncio.start_server(
        lambda r, w: handle(r, w, args.upstream, translate, log), host, int(port)
    )
    log(f"listening on {args.listen} -> {args.upstream}")
    async with server:
        await server.serve_forever()


if __name__ == "__main__":
    asyncio.run(main())
