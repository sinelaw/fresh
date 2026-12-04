#!/usr/bin/env python3
"""Fresh Remote Agent - bootstrapped via SSH stdin"""
import sys
import os
import json
import base64
import codecs
import hashlib
import stat
import shutil
import subprocess
import re
import threading
import select
import signal
import time
from concurrent.futures import ThreadPoolExecutor

CHUNK = 65536
VERSION = 1
# How often an `exec` stream says "still running" while the process is quiet.
# Must stay well below the client's STREAM_IDLE_TIMEOUT (channel.rs), which
# gives up on a stream that goes silent for that long.
EXEC_KEEPALIVE_SECS = 10

# Active background processes: id -> Popen
procs = {}
# Request IDs marked for cancellation
cancelled = set()
# Lock for thread-safe access to procs/cancelled
lock = threading.Lock()
# Lock for serializing stdout writes (prevents interleaved JSON lines)
write_lock = threading.Lock()


def send(id, **kw):
    """Send a JSON message to stdout (thread-safe)."""
    msg = {"id": id, **kw}
    line = json.dumps(msg, separators=(",", ":")) + "\n"
    with write_lock:
        sys.stdout.write(line)
        sys.stdout.flush()


def b64(data):
    """Encode bytes to base64 string."""
    return base64.b64encode(data).decode("ascii")


def unb64(s):
    """Decode base64 string to bytes."""
    return base64.b64decode(s)


def validate_path(p):
    """Validate and canonicalize a path."""
    if not p:
        raise ValueError("empty path")
    expanded = os.path.expanduser(p)
    if not os.path.isabs(expanded):
        expanded = os.path.abspath(expanded)
    return os.path.realpath(expanded)


# === File Operations ===


def cmd_read(id, p):
    """Read file contents, streaming in chunks for large files."""
    path = validate_path(p["path"])
    off = p.get("off", 0)
    length = p.get("len")

    with open(path, "rb") as f:
        if off:
            f.seek(off)
        total = 0
        while True:
            to_read = min(CHUNK, length - total) if length else CHUNK
            chunk = f.read(to_read)
            if not chunk:
                break
            total += len(chunk)
            send(id, d={"data": b64(chunk)})
            if length and total >= length:
                break
    send(id, r={"size": total})


def cmd_write(id, p):
    """Write file contents atomically."""
    path = validate_path(p["path"])
    data = unb64(p["data"])

    # Atomic write: write to temp, then rename
    tmp = f"{path}.fresh-{os.getpid()}"
    try:
        # Preserve permissions if file exists
        mode = None
        if os.path.exists(path):
            mode = os.stat(path).st_mode

        with open(tmp, "wb") as f:
            f.write(data)
            f.flush()
            os.fsync(f.fileno())

        if mode is not None:
            os.chmod(tmp, mode)

        os.replace(tmp, path)  # replace() works cross-platform, rename() fails on Windows if dest exists
    finally:
        if os.path.exists(tmp):
            try:
                os.unlink(tmp)
            except OSError:
                pass

    send(id, r={"size": len(data)})


def cmd_sudo_write(id, p):
    """Write file contents using sudo (for root-owned files).

    Uses sudo tee to write the file. Preserves original permissions and ownership.
    """
    path = validate_path(p["path"])
    data = unb64(p["data"])

    # Get original metadata to preserve permissions
    mode = p.get("mode")
    uid = p.get("uid")
    gid = p.get("gid")

    # Use sudo tee to write the file
    proc = subprocess.Popen(
        ["sudo", "tee", path],
        stdin=subprocess.PIPE,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.PIPE,
    )
    _, stderr = proc.communicate(data)

    if proc.returncode != 0:
        raise RuntimeError(f"sudo tee failed: {stderr.decode().strip()}")

    # Restore permissions and ownership if provided
    if mode is not None:
        subprocess.run(["sudo", "chmod", f"{mode:o}", path], check=True,
                       capture_output=True)
    if uid is not None and gid is not None:
        subprocess.run(["sudo", "chown", f"{uid}:{gid}", path], check=True,
                       capture_output=True)

    send(id, r={"size": len(data)})


def cmd_stat(id, p):
    """Get file/directory metadata."""
    path = validate_path(p["path"])
    follow = p.get("link", True)

    st = os.stat(path, follow_symlinks=follow)
    is_link = stat.S_ISLNK(os.lstat(path).st_mode) if follow else False

    send(
        id,
        r={
            "size": st.st_size,
            "mtime": int(st.st_mtime),
            "mode": st.st_mode,
            "uid": st.st_uid,
            "gid": st.st_gid,
            "dir": stat.S_ISDIR(st.st_mode),
            "file": stat.S_ISREG(st.st_mode),
            "link": is_link,
            # Asked here, as the remote user: the client's own uid/groups say
            # nothing about who it is on this host.
            "writable": os.access(path, os.W_OK),
        },
    )


def cmd_ls(id, p):
    """List directory contents with metadata."""
    path = validate_path(p["path"])
    entries = []

    for entry in os.scandir(path):
        try:
            st = entry.stat(follow_symlinks=False)
            is_link = entry.is_symlink()

            # For symlinks, check target type
            target_is_dir = False
            if is_link:
                try:
                    target_is_dir = entry.is_dir(follow_symlinks=True)
                except OSError:
                    pass

            entries.append(
                {
                    "name": entry.name,
                    "path": os.path.join(path, entry.name),
                    "dir": entry.is_dir(follow_symlinks=True),
                    "file": entry.is_file(follow_symlinks=True),
                    "link": is_link,
                    "link_dir": target_is_dir,
                    "size": st.st_size,
                    "mtime": int(st.st_mtime),
                    "mode": st.st_mode,
                }
            )
        except OSError:
            # Skip entries we can't stat
            pass

    send(id, r={"entries": entries})


def cmd_rm(id, p):
    """Remove a file."""
    os.unlink(validate_path(p["path"]))
    send(id, r={})


def cmd_rmdir(id, p):
    """Remove an empty directory."""
    os.rmdir(validate_path(p["path"]))
    send(id, r={})


def cmd_mkdir(id, p):
    """Create a directory."""
    path = validate_path(p["path"])
    if p.get("parents"):
        os.makedirs(path, exist_ok=True)
    else:
        os.mkdir(path)
    send(id, r={})


def cmd_mv(id, p):
    """Move/rename a file or directory.

    Uses shutil.move() to handle cross-device moves (e.g., /tmp to /etc).
    """
    shutil.move(validate_path(p["from"]), validate_path(p["to"]))
    send(id, r={})


def cmd_cp(id, p):
    """Copy a file."""
    dst = validate_path(p["to"])
    shutil.copy2(validate_path(p["from"]), dst)
    send(id, r={"size": os.path.getsize(dst)})


def cmd_realpath(id, p):
    """Get canonical absolute path."""
    send(id, r={"path": validate_path(p["path"])})


def cmd_chmod(id, p):
    """Change file permissions."""
    os.chmod(validate_path(p["path"]), p["mode"])
    send(id, r={})


def cmd_append(id, p):
    """Append data to a file (creates if doesn't exist)."""
    path = validate_path(p["path"])
    data = unb64(p["data"])
    with open(path, "ab") as f:
        f.write(data)
        f.flush()
        os.fsync(f.fileno())
    send(id, r={"size": len(data)})


def cmd_truncate(id, p):
    """Truncate or extend a file to a specified length."""
    path = validate_path(p["path"])
    os.truncate(path, p["len"])
    send(id, r={})


def cmd_patch(id, p):
    """Apply a patch recipe to create a new file from original + edits.

    Recipe format:
    - {"copy": {"off": offset, "len": length}} - copy from original file
    - {"insert": {"data": base64_data}} - insert new content

    This allows saving edits without transferring unchanged portions of the file.
    """
    src = validate_path(p["src"])  # Original file to read from
    dst = validate_path(p.get("dst", src))  # Destination (defaults to same file)
    ops = p["ops"]

    # Get original file's metadata to preserve permissions
    mode = None
    if os.path.exists(dst):
        mode = os.stat(dst).st_mode

    tmp = f"{dst}.fresh-{os.getpid()}"
    try:
        with open(src, "rb") as orig, open(tmp, "wb") as out:
            for op in ops:
                if "copy" in op:
                    off = op["copy"]["off"]
                    length = op["copy"]["len"]
                    orig.seek(off)
                    data = orig.read(length)
                    # Validate we read the expected number of bytes
                    if len(data) != length:
                        raise IOError(
                            f"cmd_patch copy: expected {length} bytes at offset {off}, "
                            f"got {len(data)} (src: {src})"
                        )
                    out.write(data)
                elif "insert" in op:
                    out.write(unb64(op["insert"]["data"]))

            out.flush()
            os.fsync(out.fileno())

        if mode is not None:
            os.chmod(tmp, mode)

        os.replace(tmp, dst)
    finally:
        if os.path.exists(tmp):
            try:
                os.unlink(tmp)
            except OSError:
                pass

    send(id, r={})


def cmd_count_lf(id, p):
    """Count newline (0x0A) bytes in a file range without returning the data."""
    path = validate_path(p["path"])
    off = p.get("off", 0)
    length = p["len"]

    count = 0
    with open(path, "rb") as f:
        if off:
            f.seek(off)
        remaining = length
        while remaining > 0:
            to_read = min(CHUNK, remaining)
            chunk = f.read(to_read)
            if not chunk:
                break
            count += chunk.count(b"\n")
            remaining -= len(chunk)
    send(id, r={"count": count})


def cmd_digest(id, p):
    """Size and SHA-256 of a file, streamed, so the file stays on this host."""
    path = validate_path(p["path"])

    h = hashlib.sha256()
    size = 0
    with open(path, "rb") as f:
        while True:
            chunk = f.read(CHUNK)
            if not chunk:
                break
            h.update(chunk)
            size += len(chunk)
    send(id, r={"size": size, "sha256": h.hexdigest()})


def cmd_exists(id, p):
    """Check if path exists."""
    try:
        path = validate_path(p["path"])
        send(id, r={"exists": os.path.exists(path)})
    except (ValueError, OSError):
        send(id, r={"exists": False})


def cmd_find_up(id, p):
    """Ancestors of a path that directly contain one of `markers`, nearest first.

    Answers the whole "climb to the project root" question in one exchange.
    Done client-side it would be a stat per directory per marker, and each of
    those is a network round trip on the editor's UI thread.
    """
    try:
        path = validate_path(p["path"])
    except (ValueError, OSError):
        send(id, r={"dirs": []})
        return

    markers = p.get("markers") or []
    max_dirs = p.get("max_dirs")
    dirs = []
    visited = 0
    current = path

    while max_dirs is None or visited < max_dirs:
        try:
            if any(os.path.exists(os.path.join(current, m)) for m in markers):
                dirs.append(current)
        except OSError:
            # Unreadable directory: skip it, keep climbing. "What we could
            # see" is the contract, same as the local implementation.
            pass
        visited += 1
        parent = os.path.dirname(current)
        if parent == current:
            break
        current = parent

    send(id, r={"dirs": dirs})


def cmd_info(id, p):
    """Get system info (home directory, cwd, temp directory, etc.)."""
    import tempfile
    send(id, r={
        "home": os.path.expanduser("~"),
        "cwd": os.getcwd(),
        "temp_dir": tempfile.gettempdir(),
        # The separator this host's paths use, so the editor is told rather
        # than guessing from how a path happens to be spelled. "/" here,
        # "\\" on a Windows host. An older agent omits it.
        "sep": os.sep,
    })


# Mirrors the local search (default_search_file and SearchQuery in the Rust
# core) so a search over SSH finds what a local one does: the whole file in
# one call; the same files skipped (the binary-extension list is checked on
# the Rust side, before the request); the text as the editor opens it, so
# offsets are where the editor will jump; `^`/`$` at every line break, whole
# words around the whole pattern, Unicode case folding and `\b`; matches in
# order and non-overlapping as Rust's find_iter gives them; line and column
# from the line's real start; and the match's line around it (without
# `\r`, and cut as the local search cuts a long one) as context. What still
# differs: the regex dialect itself (Python `re`: its
# syntax, and `.` matching, and `$` not matching before, the `\r` of a
# `\r\n`), and a file in a legacy code page other than Windows-1252 (the
# editor guesses which; this reads them all as Windows-1252).
DETECT_SAMPLE = 8 * 1024
# Control bytes no text holds (all but tab, LF, VT, FF, CR and ESC; and DEL).
BINARY_CONTROL = re.compile(b"[\x00-\x08\x0e-\x1a\x1c-\x1f\x7f]")
# Windows-1252 as the editor decodes it: its five unassigned bytes are the
# C1 controls they'd be in Latin-1.
CP1252 = {b: bytes([b]).decode("cp1252", errors="ignore") or chr(b) for b in range(0x80, 0xA0)}


def editor_text(data):
    """The file's text as the editor opens it, or None if it isn't text."""
    sample = data[:DETECT_SAMPLE]
    if b"\x00" in data or sample.startswith((b"\xff\xfe", b"\xfe\xff")):
        return None  # binary, or UTF-16, which a byte regex can't search
    if sample.startswith(b"\xef\xbb\xbf"):
        text = data[3:].decode("utf-8", errors="surrogateescape")
    elif BINARY_CONTROL.search(sample):
        return None
    else:
        try:
            # UTF-8 if the sample is, allowing a character cut at its end.
            decoder = codecs.getincrementaldecoder("utf-8")()
            decoder.decode(sample, final=len(data) <= DETECT_SAMPLE)
            text = data.decode("utf-8", errors="surrogateescape")
        except UnicodeDecodeError:
            text = data.decode("latin-1").translate(CP1252)
    # A Classic-Mac file (mostly lone `\r` line breaks) has them made `\n`.
    head = text.encode("utf-8", errors="surrogateescape")[:DETECT_SAMPLE]
    crlf = head.count(b"\r\n")
    cr, lf = head.count(b"\r") - crlf, head.count(b"\n") - crlf
    if cr > lf and cr > crlf and "\r" in text[:-1]:
        text = text.replace("\r\n", "\n").replace("\r", "\n")
    return text


def cmd_search_file(id, p):
    """Search a file for a pattern, returning matches with line/column info."""
    path = validate_path(p["path"])
    pattern = p["pattern"]
    fixed_string = p.get("fixed_string", True)
    case_sensitive = p.get("case_sensitive", True)
    whole_word = p.get("whole_word", False)
    max_matches = p.get("max_matches", 100)
    # The local search's own limits, sent with each request.
    max_file_size = p["max_file_size"]
    context_bytes = p["context_bytes"]

    size = os.path.getsize(path)
    text = None
    if max_matches > 0 and 0 < size <= max_file_size:
        with open(path, "rb") as f:
            text = editor_text(f.read())
    if text is None:
        return send(id, r={"matches": []})

    pat = re.escape(pattern) if fixed_string else pattern
    if whole_word:
        pat = r"\b(?:" + pat + r")\b"
    flags = re.MULTILINE
    if not case_sensitive:
        flags |= re.IGNORECASE
    if not fixed_string and "\n" in pattern:
        flags |= re.DOTALL
    regex = re.compile(pat, flags)

    def encode(s):
        return s.encode("utf-8", errors="surrogateescape")

    def continues(b):
        return b & 0xC0 == 0x80

    matches = []
    last_end = None
    char_pos, byte_pos = 0, 0  # a character offset and its byte offset
    line, line_start, line_start_byte = 1, 0, 0  # the line at char_pos
    for m in regex.finditer(text):
        start, end = m.start(), m.end()
        # As Rust's find_iter: no empty match where the last match ended.
        if start == end and start == last_end:
            continue
        last_end = end
        between = text[char_pos:start]
        last_newline = between.rfind("\n")
        if last_newline != -1:
            line += between.count("\n")
            line_start = char_pos + last_newline + 1
            line_start_byte = byte_pos + len(encode(between[:last_newline + 1]))
        byte_pos += len(encode(between))
        char_pos = start
        # The line around the match, context_bytes at most on each side, cut
        # where a character starts — as the local search gives it.
        head = encode(text[max(line_start, start - context_bytes):start])
        if len(head) > context_bytes:
            cut = len(head) - context_bytes
            while cut < len(head) and continues(head[cut]):
                cut += 1
            head = head[cut:]
        newline = text.find("\n", start, end + context_bytes)
        if start <= newline < end:
            body, tail = encode(text[start:newline]), b""
        else:
            body = encode(text[start:end])
            tail = encode(text[end:newline if newline != -1 else end + context_bytes])
            if len(tail) > context_bytes:
                cut = context_bytes
                while cut > 0 and continues(tail[cut]):
                    cut -= 1
                tail = tail[:cut]
        context = head + body + tail
        if context.endswith(b"\r"):
            context = context[:-1]
        matches.append({
            "byte_offset": byte_pos,
            "length": len(encode(text[start:end])),
            "line": line,
            "column": byte_pos - line_start_byte + 1,
            "context": context.decode("utf-8", errors="replace"),
            "context_offset": len(head),
        })
        if len(matches) >= max_matches:
            break
    send(id, r={"matches": matches})


# === Process Operations ===


def signal_group(proc, sig):
    """Send `sig` to the process group `proc` leads (it was started in a
    session of its own), or to `proc` alone where there are no groups."""
    try:
        if os.name == "posix":
            os.killpg(proc.pid, sig)
        else:
            proc.send_signal(sig)
    except (ProcessLookupError, PermissionError, OSError):
        pass


def stop_process(proc, grace=2):
    """Stop `proc` and everything it started: SIGTERM to its group, then,
    after `grace` seconds, SIGKILL to whatever of the group is left (the
    leader may be gone while its children run on)."""
    signal_group(proc, signal.SIGTERM)
    try:
        proc.wait(timeout=grace)
    except subprocess.TimeoutExpired:
        pass
    if os.name == "posix":
        signal_group(proc, signal.SIGKILL)
    elif proc.poll() is None:
        proc.kill()


def cmd_exec(id, p):
    """Execute a process with streaming output."""
    cwd = validate_path(p["cwd"]) if p.get("cwd") else None
    cmd = p["cmd"]
    args = p.get("args", [])

    try:
        proc = subprocess.Popen(
            [cmd] + args,
            cwd=cwd,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            # A session (and so a process group) of its own, so stopping it
            # reaches what it starts.
            start_new_session=(os.name == "posix"),
        )
    except FileNotFoundError:
        send(id, e=f"command not found: {cmd}")
        return
    except PermissionError:
        send(id, e=f"permission denied: {cmd}")
        return

    with lock:
        procs[id] = proc

    def stream_output():
        """Stream process output in a background thread."""
        try:
            # Pipes still open; one at EOF leaves the set or select() reports it forever.
            live = [proc.stdout, proc.stderr]
            last_sent = time.monotonic()
            while proc.poll() is None:
                # Check for cancellation
                if id in cancelled:
                    stop_process(proc)
                    send(id, e="cancelled")
                    return

                if live:
                    readable, _, _ = select.select(live, [], [], 0.05)
                else:
                    time.sleep(0.05)
                    readable = []
                for fd in readable:
                    # os.read, not fd.read(n): the latter blocks until n bytes or
                    # EOF, so a quiet command streamed nothing until it exited.
                    data = os.read(fd.fileno(), CHUNK)
                    if not data:
                        live.remove(fd)
                        continue
                    key = "out" if fd == proc.stdout else "err"
                    send(id, d={key: b64(data)})
                    last_sent = time.monotonic()

                # A quiet process is not a dead link; say so on the keepalive cadence.
                if time.monotonic() - last_sent >= EXEC_KEEPALIVE_SECS:
                    send(id, d={})
                    last_sent = time.monotonic()

            # Drain any remaining output
            out, err = proc.communicate(timeout=5)
            if out:
                send(id, d={"out": b64(out)})
            if err:
                send(id, d={"err": b64(err)})

            send(id, r={"code": proc.returncode})
        except Exception as e:
            send(id, e=str(e))
        finally:
            with lock:
                procs.pop(id, None)
                cancelled.discard(id)

    threading.Thread(target=stream_output, daemon=True).start()


def cmd_kill(id, p):
    """Kill a background process."""
    target_id = p["id"]
    with lock:
        proc = procs.get(target_id)

    if proc:
        stop_process(proc)
        send(id, r={})
    else:
        send(id, e="process not found")


def cmd_cancel(id, p):
    """Cancel an in-flight request."""
    target_id = p["id"]
    cancelled.add(target_id)

    with lock:
        proc = procs.get(target_id)
    if proc:
        # The streaming thread finishes the stop (`stop_process`).
        signal_group(proc, signal.SIGTERM)

    send(id, r={})


def cmd_walk_entries(id, p):
    """Recursively walk a directory, streaming entries in batches.

    The general form of cmd_walk_files: honours include_hidden, include_dirs
    and max_depth, and carries each entry's kind, mtime and size, which
    scandir has already stat'd.
    """
    root = validate_path(p["path"])
    skip_dirs = set(p.get("skip_dirs", []))
    include_hidden = bool(p.get("include_hidden", False))
    include_dirs = bool(p.get("include_dirs", False))
    max_depth = p.get("max_depth")
    if max_depth is None:
        max_depth = 1 << 62
    max_files = p.get("max_files", 50000)
    batch_size = 500

    count = 0
    batch = []
    # (dir, depth); depth 1 is a direct child of root.
    stack = [(root, 1)]

    while stack:
        if id in cancelled:
            send(id, r={"count": count, "cancelled": True})
            return

        d, depth = stack.pop()
        if depth > max_depth:
            continue
        try:
            entries = os.scandir(d)
        except OSError:
            continue

        for entry in entries:
            if id in cancelled:
                send(id, r={"count": count, "cancelled": True})
                return

            if not include_hidden and entry.name.startswith("."):
                continue

            try:
                is_dir = entry.is_dir(follow_symlinks=False)
                is_link = entry.is_symlink()
                kind = "dir" if is_dir else ("symlink" if is_link else "file")

                if not is_dir or include_dirs:
                    try:
                        st = entry.stat(follow_symlinks=False)
                        mtime, size = st.st_mtime, st.st_size
                    except OSError:
                        mtime, size = 0, 0
                    batch.append({
                        "rel": os.path.relpath(entry.path, root),
                        "kind": kind,
                        "mtime": mtime,
                        "size": size,
                    })
                    count += 1
                    if len(batch) >= batch_size:
                        send(id, d={"entries": batch})
                        batch = []
                    if count >= max_files:
                        if batch:
                            send(id, d={"entries": batch})
                        send(id, r={"count": count, "truncated": True})
                        return

                if is_dir and entry.name not in skip_dirs:
                    stack.append((entry.path, depth + 1))
            except OSError:
                continue

    if batch:
        send(id, d={"entries": batch})
    send(id, r={"count": count})


def cmd_walk_files(id, p):
    """Recursively walk a directory, streaming file paths in batches.

    Skips hidden entries (dot-prefixed) and directories in skip_dirs.
    Sends batches of relative paths as streaming data messages.
    Stops after max_files (default 50000).
    """
    root = validate_path(p["path"])
    skip_dirs = set(p.get("skip_dirs", []))
    max_files = p.get("max_files", 50000)
    batch_size = 500

    count = 0
    batch = []
    stack = [root]

    while stack:
        if id in cancelled:
            send(id, r={"count": count, "cancelled": True})
            return

        d = stack.pop()
        try:
            entries = os.scandir(d)
        except OSError:
            continue

        for entry in entries:
            if id in cancelled:
                send(id, r={"count": count, "cancelled": True})
                return

            if entry.name.startswith("."):
                continue

            try:
                if entry.is_file(follow_symlinks=False):
                    rel = os.path.relpath(entry.path, root)
                    batch.append(rel)
                    count += 1
                    if len(batch) >= batch_size:
                        send(id, d={"files": batch})
                        batch = []
                    if count >= max_files:
                        if batch:
                            send(id, d={"files": batch})
                        send(id, r={"count": count})
                        return
                elif entry.is_dir(follow_symlinks=False):
                    if entry.name not in skip_dirs:
                        stack.append(entry.path)
            except OSError:
                continue

    if batch:
        send(id, d={"files": batch})
    send(id, r={"count": count})


# === Method dispatch ===

METHODS = {
    "read": cmd_read,
    "write": cmd_write,
    "sudo_write": cmd_sudo_write,
    "stat": cmd_stat,
    "ls": cmd_ls,
    "rm": cmd_rm,
    "rmdir": cmd_rmdir,
    "mkdir": cmd_mkdir,
    "mv": cmd_mv,
    "cp": cmd_cp,
    "realpath": cmd_realpath,
    "chmod": cmd_chmod,
    "append": cmd_append,
    "truncate": cmd_truncate,
    "patch": cmd_patch,
    "count_lf": cmd_count_lf,
    "digest": cmd_digest,
    "exists": cmd_exists,
    "find_up": cmd_find_up,
    "info": cmd_info,
    "search_file": cmd_search_file,
    "exec": cmd_exec,
    "kill": cmd_kill,
    "cancel": cmd_cancel,
    "walk_files": cmd_walk_files,
    "walk_entries": cmd_walk_entries,
}


def handle_request(line):
    """Parse and handle a single request."""
    try:
        req = json.loads(line)
    except json.JSONDecodeError as e:
        send(0, e=f"parse error: {e}")
        return

    id = req.get("id", 0)
    method = req.get("m")
    params = req.get("p", {})

    if method not in METHODS:
        send(id, e=f"unknown method: {method}")
        return

    try:
        METHODS[method](id, params)
    except PermissionError as e:
        send(id, e=f"permission denied: {e}")
    except FileNotFoundError as e:
        send(id, e=f"not found: {e}")
    except IsADirectoryError as e:
        send(id, e=f"is a directory: {e}")
    except NotADirectoryError as e:
        send(id, e=f"not a directory: {e}")
    except OSError as e:
        send(id, e=f"os error: {e}")
    except Exception as e:
        send(id, e=str(e))


def main():
    """Main entry point."""
    # Send ready message
    send(0, ok=True, v=VERSION)

    # Thread pool for concurrent request handling.
    # File I/O requests (read, count_lf, stat, etc.) can execute in parallel,
    # which is important when the editor pipelines many count_lf requests
    # during line-feed scanning of large files.
    pool = ThreadPoolExecutor(max_workers=64)

    # Process requests from stdin
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        pool.submit(handle_request, line)

    pool.shutdown(wait=True)


if __name__ == "__main__":
    main()
