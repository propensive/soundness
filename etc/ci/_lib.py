"""Shared helpers for soundness local-CI attestation tooling.

Two responsibilities:

  1. Parse `etc/ci/inputs` (the canonical CI input-set definition, in the syntax
     of a `.dockerignore`, which it used to be)
     and decide which tracked files are part of the CI input set, then compute
     a deterministic SHA-256 digest over them. The algorithm only uses git, so
     GitHub Actions can verify the digest without docker.

  2. Canonicalise the in-toto statement JSON for signing/verification.

This module is imported by the bash entry points in the same directory.
"""

from __future__ import annotations

import hashlib
import json
import re
import subprocess
import sys
from pathlib import Path
from typing import Iterable


# ---- parsing the input set's exclusions (`.dockerignore` syntax) ---------------

# Where a commit keeps the list, in the order they are looked for: commits from before the list
# moved have it as `.dockerignore`.
EXCLUSIONS = ("etc/ci/inputs", ".dockerignore")


def _parse_dockerignore(path: Path) -> list[tuple[bool, str]]:
    if not path.exists():
        return []
    out: list[tuple[bool, str]] = []
    for raw in path.read_text(encoding="utf-8").splitlines():
        line = raw.strip()
        if not line or line.startswith("#"):
            continue
        negate = line.startswith("!")
        if negate:
            line = line[1:].lstrip()
        if line.startswith("./"):
            line = line[2:]
        elif line.startswith("/"):
            line = line[1:]
        # Strip trailing slash (docker treats `foo/` like `foo` for our purposes:
        # both exclude the directory and everything underneath).
        if line.endswith("/"):
            line = line[:-1]
        if not line:
            continue
        out.append((negate, line))
    return out


def _pattern_to_regex(pat: str) -> re.Pattern[str]:
    r"""Translate a docker-style ignore pattern to a regex matching the full path.

    Supported:
      *      matches any sequence of non-slash characters
      ?      matches a single non-slash character
      **/    matches zero or more leading directory components (".*/")
      /**    matches zero or more trailing path components
      **     in other positions matches any sequence including slashes
      All other characters are literal.
    """
    chars: list[str] = ["^"]
    i = 0
    n = len(pat)
    while i < n:
        # Three-char lookahead for `**/`
        if pat[i:i + 3] == "**/":
            chars.append("(?:.*/)?")
            i += 3
            continue
        # Two-char lookahead for `/**`
        if pat[i:i + 3] == "/**" and (i + 3 == n or pat[i + 3] == "/"):
            # `foo/**` matches `foo`, `foo/x`, `foo/x/y` …
            chars.append("(?:/.*)?")
            i += 3
            continue
        if pat[i:i + 2] == "**":
            chars.append(".*")
            i += 2
            continue
        c = pat[i]
        if c == "*":
            chars.append("[^/]*")
            i += 1
        elif c == "?":
            chars.append("[^/]")
            i += 1
        else:
            chars.append(re.escape(c))
            i += 1
    chars.append("$")
    return re.compile("".join(chars))


def _matches(path: str, regex: re.Pattern[str]) -> bool:
    """A pattern matches `path` if it matches the path itself or any ancestor
    directory of it (so excluding a directory excludes its contents)."""
    if regex.match(path):
        return True
    parts = path.split("/")
    for i in range(1, len(parts)):
        if regex.match("/".join(parts[:i])):
            return True
    return False


def is_excluded(path: str, patterns: list[tuple[bool, str]]) -> bool:
    excluded = False
    for negate, pat in patterns:
        regex = _pattern_to_regex(pat)
        if _matches(path, regex):
            excluded = not negate
    return excluded


# ---- git plumbing -------------------------------------------------------------

def _load_exclusions(root: Path, commit: str) -> list[tuple[bool, str]]:
    """Read the list of exclusions from `commit` (`etc/ci/inputs`, or `.dockerignore`
    in a commit from before it moved), or fall back to the working tree if neither
    is tracked there. The latter is needed only when bootstrapping — once the list
    is committed, every digest computation is a pure function of the commit."""
    for path in EXCLUSIONS:
        try:
            data = subprocess.check_output(
                ["git", "show", f"{commit}:{path}"],
                stderr=subprocess.DEVNULL,
            )
        except subprocess.CalledProcessError:
            continue
        tmp = root / ".soundness-ci-inputs.tmp"
        tmp.write_bytes(data)
        patterns = _parse_dockerignore(tmp)
        tmp.unlink()
        return patterns
    for path in EXCLUSIONS:
        fallback = root / path
        if fallback.exists():
            return _parse_dockerignore(fallback)
    return []


def _repo_root() -> Path:
    return Path(
        subprocess.check_output(["git", "rev-parse", "--show-toplevel"]).decode().strip()
    )


def _ls_tree(commit: str = "HEAD") -> Iterable[tuple[str, str]]:
    """Yield (blob_sha, path) for every tracked file at `commit`. NUL-separated
    so paths with spaces or special chars are safe."""
    raw = subprocess.check_output(["git", "ls-tree", "-r", "-z", commit])
    for entry in raw.split(b"\0"):
        if not entry:
            continue
        header, path_bytes = entry.split(b"\t", 1)
        mode, type_, sha = header.split(b" ")
        if type_ != b"blob":
            continue
        yield sha.decode("ascii"), path_bytes.decode("utf-8")


def _batch_sha256(blob_shas: list[str]) -> list[str]:
    """Pass `blob_shas` through a single `git cat-file --batch` process and
    return the SHA-256 of each blob's content. Order is preserved.

    Writing all SHAs up front and then reading every response is unsafe:
    for a tree of any real size, git's blob output (many MB) fills its
    stdout pipe and blocks git, while the parent is still writing to git's
    stdin (also pipe-bounded), so neither side makes progress. We feed
    stdin from a background thread so the main thread can drain stdout
    concurrently."""
    if not blob_shas:
        return []
    import threading

    proc = subprocess.Popen(
        ["git", "cat-file", "--batch"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
    )
    assert proc.stdin is not None and proc.stdout is not None

    write_error: list[BaseException] = []

    def write_input() -> None:
        try:
            for sha in blob_shas:
                proc.stdin.write((sha + "\n").encode("ascii"))
            proc.stdin.close()
        except BrokenPipeError:
            pass
        except BaseException as e:  # noqa: BLE001
            write_error.append(e)

    writer = threading.Thread(target=write_input, daemon=True)
    writer.start()

    out: list[str] = []
    for _ in blob_shas:
        header = proc.stdout.readline().decode().rstrip("\n")
        # Format: "<sha> <type> <size>" — type must be "blob".
        parts = header.split()
        if len(parts) != 3 or parts[1] != "blob":
            raise RuntimeError(f"unexpected git cat-file output: {header!r}")
        size = int(parts[2])
        content = proc.stdout.read(size)
        # Consume the trailing newline emitted after content.
        proc.stdout.read(1)
        out.append(hashlib.sha256(content).hexdigest())

    writer.join()
    if write_error:
        raise write_error[0]
    proc.wait()
    if proc.returncode != 0:
        raise RuntimeError(f"git cat-file exited with status {proc.returncode}")
    return out


# ---- public API ---------------------------------------------------------------

def compute_input_digest(commit: str = "HEAD") -> str:
    """Return a hex SHA-256 over the CI input set at `commit`.

    Algorithm:
      1. `git ls-tree -r <commit>` → tracked paths + blob SHAs.
      2. Filter through `etc/ci/inputs` (loaded from `<commit>` *not* working tree).
      3. Sort surviving paths lexicographically (LC_ALL=C / Python default).
      4. For each, emit "<sha256-of-blob-content>  <path>\\n" (two-space separator).
      5. SHA-256 the concatenation. Return hex.
    """
    root = _repo_root()
    patterns = _load_exclusions(root, commit)

    entries: list[tuple[str, str]] = []  # (path, blob_sha)
    for blob_sha, path in _ls_tree(commit):
        if is_excluded(path, patterns):
            continue
        entries.append((path, blob_sha))
    entries.sort(key=lambda x: x[0])

    content_shas = _batch_sha256([blob_sha for _, blob_sha in entries])
    h = hashlib.sha256()
    for (path, _), content_sha in zip(entries, content_shas):
        h.update(f"{content_sha}  {path}\n".encode("utf-8"))
    return h.hexdigest()


def compute_filtered_tree(commit: str = "HEAD") -> str:
    """Return the SHA of a git *tree object* holding exactly the CI input set at
    `commit`: the commit's tree with every path removed which `etc/ci/inputs` excludes.

    This is the key attestation notes are attached to. Unlike the commit SHA it
    depends only on the relevant content, so an attestation made on a branch
    is still found after the commit is squashed, rebased or amended, provided
    the input set is unchanged. Unlike the manifest digest above it is a real
    git object, so `git notes` can annotate it directly.

    Algorithm (all git plumbing, against a throwaway index so the caller's real
    index is never touched):
      1. `git read-tree <commit>` into the temporary index.
      2. `git update-index --force-remove` every tracked path that
         `etc/ci/inputs` (read from `<commit>`) excludes.
      3. `git write-tree` → the filtered tree SHA. The object is written to the
         object database; that is intentional, since the note will point at it.
    """
    import os
    import tempfile

    root = _repo_root()
    patterns = _load_exclusions(root, commit)
    excluded = [path for _, path in _ls_tree(commit) if is_excluded(path, patterns)]

    with tempfile.TemporaryDirectory() as tmp:
        env = dict(os.environ, GIT_INDEX_FILE=os.path.join(tmp, "index"))
        subprocess.check_call(["git", "read-tree", commit], env=env)
        if excluded:
            subprocess.run(
                ["git", "update-index", "--force-remove", "-z", "--stdin"],
                input=b"".join(p.encode("utf-8") + b"\0" for p in excluded),
                env=env,
                check=True,
            )
        return subprocess.check_output(["git", "write-tree"], env=env).decode().strip()


def canonical_json(obj) -> bytes:
    """Stable JSON encoding for signing/verification.

    Sorted keys, no insignificant whitespace, UTF-8, ensure_ascii=False so the
    encoding is well-defined for non-ASCII content."""
    return json.dumps(
        obj, sort_keys=True, separators=(",", ":"), ensure_ascii=False
    ).encode("utf-8")


# ---- CLI dispatch (used by bash wrappers) -------------------------------------

def _cli() -> int:
    if len(sys.argv) < 2:
        print("usage: _lib.py {input-digest|filtered-tree|list-inputs|canonicalize}", file=sys.stderr)
        return 2
    cmd = sys.argv[1]
    if cmd == "input-digest":
        commit = sys.argv[2] if len(sys.argv) > 2 else "HEAD"
        print(compute_input_digest(commit))
        return 0
    if cmd == "filtered-tree":
        commit = sys.argv[2] if len(sys.argv) > 2 else "HEAD"
        print(compute_filtered_tree(commit))
        return 0
    if cmd == "canonicalize":
        obj = json.load(sys.stdin)
        sys.stdout.buffer.write(canonical_json(obj))
        return 0
    if cmd == "list-inputs":
        # Diagnostic: print the surviving input paths (for tuning etc/ci/inputs).
        commit = sys.argv[2] if len(sys.argv) > 2 else "HEAD"
        root = _repo_root()
        patterns = _load_exclusions(root, commit)
        for _, path in _ls_tree(commit):
            if not is_excluded(path, patterns):
                print(path)
        return 0
    print(f"unknown command: {cmd}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(_cli())
