#!/usr/bin/env bash
#
# Run a full, from-scratch build and the test suite locally. On success, sign
# an attestation over the CI input digest and attach it as a git note keyed by
# the *filtered tree* of HEAD (the commit's tree minus every path which
# etc/ci/inputs excludes; see etc/ci/compute-filtered-tree.sh).
#
# Keying by the filtered tree rather than the commit means the attestation
# depends only on the relevant content: a squash, rebase or amend that leaves
# the input set unchanged still finds it. (A squash of a branch that is behind
# `main` produces a tree nobody has built, so that will NOT verify — rebase
# before merging.)
#
# The build runs in a throwaway git worktree checked out at HEAD, so it always
# starts from a clean build cache (no reused `out/`) and compiles exactly the
# committed tree the digest is taken over — never the dirty working tree.
#
# Environment:
#   SOUNDNESS_CI_KEY  path to the private SSH key used for signing
#                     (default: ~/.ssh/id_ed25519)
#   SOUNDNESS_CI_SKIP_BUILD=1
#                     skip the build/test step (use only when you know the
#                     inputs are unchanged from an existing attestation)
#
# Exit codes:
#   0  attestation written to refs/notes/ci-attestation for HEAD's filtered tree
#   1  tests failed, prerequisites missing, or signing error
#
# After success, run `make push` (or `git push && git push origin
# refs/notes/ci-attestation`) to publish the attestation alongside commits.

set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

NOTES_REF="refs/notes/ci-attestation"
HEAD_SHA=$(git rev-parse HEAD)
SIGNER=$(git config user.email)

# Pick a signing key: $SOUNDNESS_CI_KEY if set, otherwise the first existing
# default (ed25519 preferred, then rsa).
if [[ -n "${SOUNDNESS_CI_KEY:-}" ]]; then
  KEY="$SOUNDNESS_CI_KEY"
elif [[ -f "$HOME/.ssh/id_ed25519" ]]; then
  KEY="$HOME/.ssh/id_ed25519"
elif [[ -f "$HOME/.ssh/id_rsa" ]]; then
  KEY="$HOME/.ssh/id_rsa"
else
  KEY=""
fi

if [[ -z "$SIGNER" ]]; then
  echo "fatal: git config user.email is empty" >&2
  exit 1
fi
if [[ -z "$KEY" || ! -f "$KEY" ]]; then
  echo "fatal: no signing key found (tried \$SOUNDNESS_CI_KEY, ~/.ssh/id_ed25519, ~/.ssh/id_rsa)" >&2
  exit 1
fi
if ! grep -q "^$SIGNER " etc/ci/allowed_signers 2>/dev/null; then
  echo "fatal: $SIGNER is not listed in etc/ci/allowed_signers" >&2
  exit 1
fi

DIGEST=$(etc/ci/compute-input-digest.sh)
TREE=$(etc/ci/compute-filtered-tree.sh)
echo "input digest: $DIGEST" >&2
echo "input tree:   $TREE" >&2
echo "commit:       $HEAD_SHA" >&2
echo "signer:       $SIGNER" >&2

# Fast path: the filtered tree already carries a valid attestation. Because the
# note is keyed by content, this covers HEAD itself, any rewrite of HEAD, and
# any ancestor that differed only outside the input set (docs, .github, …).
if git notes --ref="$NOTES_REF" show "$TREE" >/dev/null 2>&1 \
   && etc/ci/verify-attest.sh >/dev/null 2>&1; then
  echo "Filtered tree $TREE already has a valid attestation." >&2
  exit 0
fi

# Transition path: attestations made before notes were keyed by tree are
# attached to commits. If HEAD or a recent ancestor has one for this exact
# digest, copy it onto the tree so it is found by content from now on. Delete
# this block once no commit-keyed notes remain in use.
for ancestor in $(git log --format='%H' -n 51 HEAD 2>/dev/null); do
  if ! git notes --ref="$NOTES_REF" show "$ancestor" >/dev/null 2>&1; then
    continue
  fi
  NOTE=$(git notes --ref="$NOTES_REF" show "$ancestor")
  AD=$(echo "$NOTE" \
    | python3 -c 'import json,sys; print(json.load(sys.stdin)["statement"]["subject"][0]["digest"]["sha256"])' \
    2>/dev/null || true)
  if [[ "$AD" == "$DIGEST" ]]; then
    echo "$NOTE" | git notes --ref="$NOTES_REF" add -f -F - "$TREE"
    if etc/ci/verify-attest.sh >/dev/null 2>&1; then
      echo "Re-used commit-keyed attestation from $ancestor (input digest unchanged); now keyed by tree $TREE." >&2
      exit 0
    fi
    git notes --ref="$NOTES_REF" remove "$TREE" >/dev/null 2>&1 || true
  fi
done

# Slow path: do a full clean build and run the test suite locally.
#
# We build inside a throwaway detached worktree pinned to HEAD. A fresh worktree
# has no `out/`, so the compile starts from a clean cache every time, and it
# builds the exact committed tree the digest is computed over rather than the
# developer's (possibly dirty) working tree. The developer's own `out/` is left
# untouched. Output is tee'd to a log here in the original tree because the
# build is verbose and a real failure can scroll far off-screen.
#
# `--no-daemon` makes each mill invocation its own short-lived JVM that exits
# when the command finishes. That keeps this attest fully self-contained: it
# never starts or stops a shared mill daemon, so concurrent attests (or an
# interactive `mill -w`) on the same machine can't interfere with each other,
# and the compile JVM releases its heap before the tests start — no
# `mill shutdown` needed. The tests themselves run through the user's `fume` daemon, each suite
# in a JVM of its own (`make ci` is `fume run --fork`, over the umbrella assembly named in
# `.pyrocosm/fume/config.tel`);
# fume sees that its output is not a terminal and prints a plain report.
#
# `-j $JOBS` caps how many modules compile concurrently. Each parallel module is
# a separate Scala compiler holding live state, so this bounds peak heap. On a
# 12-core box, -j 6 compiles the clean tree as fast as -j 12 (the build is
# dependency-graph bound) while peaking ~1.5 GB lower — headroom that keeps a
# single attest from swapping the machine. Override with SOUNDNESS_CI_JOBS.
JOBS="${SOUNDNESS_CI_JOBS:-6}"

# `make wasm-e2e` links the `.wasi` backends into a Wasm component. Proscala 1.0.0's Scala.js
# scalalib for Scala 3.10.0 could not link one (its `ArrayBuilder`, `Buffer` and `IndexedBuffer`
# lacked the `core/isWebAssembly` guards), so the stage was skipped on that release; 1.0.1 fixes
# it, and the stage runs on every toolchain.
WASM_STEP="make wasm-e2e"

wasm_e2e() { CLAUDECODE=1 make wasm-e2e; }

# The Scala Native stages need Native artifacts for the compiler in use: Scala Native's own
# compiler plugin, published for each released Scala version, and Proscala's `tasty-core` and
# `proscala-library` compiled with it. Neither exists for a build of Scala's `main` line (3.11.0),
# so on that pin the three stages are skipped, and the statement records that they were. They
# run again as soon as the pin names a compiler which has the artifacts.
if grep -q '^  val scalaVersion = "3\.11\.' build.mill; then
  NATIVE_STEP="skipped: no Scala Native artifacts exist for the pinned compiler"
  native_stage() { echo "Skipping the Scala Native stages: no artifacts for the pinned compiler" >&2; }
else
  NATIVE_STEP="./mill --no-daemon -j 6 --ticker false soundness.native.compile && ./mill --no-daemon -j 6 --ticker false nativelink.binary && ./out/nativelink/binary.dest/soundness-native && ./mill --no-daemon -j 6 --ticker false nativelink.testSuites"
  native_stage() {
    CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false soundness.native.compile \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false nativelink.binary \
      && ./out/nativelink/binary.dest/soundness-native \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false nativelink.testSuites
  }
fi

# `jslink` checks what it computes, so it is run as well as linked, where there is a `node` to
# run it with; where there is none it is only linked, and the statement says which it was.
if command -v node > /dev/null; then
  JSLINK_STEP="./mill --no-daemon -j 6 --ticker false jslink.fastLinkJS && ./mill --no-daemon -j 6 --ticker false jslink.run"
  jslink_run() { CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false jslink.run; }
else
  JSLINK_STEP="./mill --no-daemon -j 6 --ticker false jslink.fastLinkJS (not run: no node)"
  jslink_run() { echo "node is not on the path: jslink was linked, but not run" >&2; }
fi

if [[ "${SOUNDNESS_CI_SKIP_BUILD:-0}" != "1" ]]; then
  mkdir -p out
  LOG="out/attest-$(date -u +%Y%m%dT%H%M%SZ).log"
  WORKTREE_PARENT=$(mktemp -d)
  WORKTREE="$WORKTREE_PARENT/build"
  echo "Running full clean build + test suite in $WORKTREE (-j $JOBS); full output → $LOG" >&2
  git worktree add --detach "$WORKTREE" "$HEAD_SHA" >&2

  set +e
  (
    cd "$WORKTREE" || exit 1
    # The `xek` builder is not stored in the repo or any JAR; fetch the pinned release
    # into `dist/xek` so the test suite (the `Enclave` rig and the ethereal/profanity tests,
    # which shell out to it to package their fixtures) can find it. It is not part of the
    # Soundness (Mill) build.
    # `soundness.all` is the JVM + WASI surface. `soundness.js` cross-compiles the
    # whole Scala.js-capable surface under `-scalajs`, which the JVM pipeline can't
    # catch — gating it here stops `main` from silently drifting into `-scalajs`-only
    # capture-checking breakage (there are no JS tests to run; compiling is the check).
    # `nativelink.binary` links a representative slice of the Native-capable modules into a
    # real executable and runs it (the FFI, filesystem, sockets, supervisors, pseudo-terminal
    # and OpenSSL scenarios), and `nativelink.testSuites` links and runs the enrolled test
    # suites natively: the only stages that catch a `java.*` API Scala Native lacks, or a
    # platform twin that compiles but misbehaves. `make wasm-e2e` then links the `.wasi`
    # backends into a real Wasm component and runs its scenarios under wasmtime — the only
    # stage that exercises the WIT ABI at runtime. `benches.compile` compiles (never runs) every
    # benchmark module: they are in neither `soundness.all` nor the test aggregate, and six of
    # them once rotted for weeks behind a collection change nobody compiled them against.
    make xek-fetch \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false soundness.all.compile \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false soundness.js.compile \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false 'sizes[_].fastLinkJS' \
      && python3 etc/check-link-size.py \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false jslink.fastLinkJS \
      && jslink_run \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false benches.compile \
      && native_stage \
      && CLAUDECODE=1 ./mill --no-daemon -j "$JOBS" --ticker false test.assembly \
      && make ci \
      && wasm_e2e
  ) 2>&1 | tee "$LOG"
  rc=${PIPESTATUS[0]}
  set -e

  # Tear the worktree down on both paths; don't add a second `trap … EXIT`, it
  # would clobber the statement-tempdir trap installed below.
  git worktree remove --force "$WORKTREE" 2>/dev/null || rm -rf "$WORKTREE"
  rm -rf "$WORKTREE_PARENT"

  if [[ $rc -ne 0 ]]; then
    echo >&2
    echo "build/test exited with $rc. Full log at $LOG" >&2
    echo "Last 80 lines of the log:" >&2
    echo "----" >&2
    tail -n 80 "$LOG" >&2
    exit $rc
  fi
fi

# Build the in-toto statement and sign it.
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
STMT="$TMP/statement.json"
ENV_FILE="$TMP/envelope.json"

python3 - "$DIGEST" "$TREE" "$SIGNER" "$HEAD_SHA" "$WASM_STEP" "$NATIVE_STEP" "$JSLINK_STEP" > "$STMT" <<'PY'
import datetime, json, sys
digest, tree, signer, commit, wasm_step, native_step, jslink_step = sys.argv[1:8]
mill_version = open(".mill-version").read().strip()
now = datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
statement = {
    "_type": "https://in-toto.io/Statement/v1",
    # `sha256` is the manifest digest of the input set; `gitTree` is the SHA of
    # the filtered git tree holding the same content (the note's key).
    "subject": [{"name": "soundness-ci-inputs", "digest": {"sha256": digest, "gitTree": tree}}],
    "predicateType": "https://soundness.dev/local-ci/v1",
    "predicate": {
        "commands": [
            "./mill --no-daemon -j 6 --ticker false soundness.all.compile",
            "./mill --no-daemon -j 6 --ticker false soundness.js.compile",
            "./mill --no-daemon -j 6 --ticker false 'sizes[_].fastLinkJS' && python3 etc/check-link-size.py",
            jslink_step,
            "./mill --no-daemon -j 6 --ticker false benches.compile",
            native_step,
            "./mill --no-daemon -j 6 --ticker false test.assembly",
            "make ci",
            wasm_step,
        ],
        "ranAt": now,
        "ranBy": signer,
        "commit": commit,
        "tooling": {"mill": mill_version},
        "result": "pass",
    },
}
# Canonical encoding is used for signing.
import sys
sys.stdout.buffer.write(
    json.dumps(statement, sort_keys=True, separators=(",", ":"), ensure_ascii=False).encode("utf-8")
)
PY

# `ssh-keygen -Y sign` writes the signature to <file>.sig
ssh-keygen -Y sign -f "$KEY" -n soundness-ci "$STMT" >/dev/null 2>&1

# Build the envelope: { "statement": <statement>, "signature": <pem> }
python3 - "$STMT" "$STMT.sig" > "$ENV_FILE" <<'PY'
import json, sys
with open(sys.argv[1], "rb") as f:
    statement = json.loads(f.read())
with open(sys.argv[2]) as f:
    signature = f.read()
envelope = {"statement": statement, "signature": signature}
print(json.dumps(envelope, indent=2, sort_keys=True, ensure_ascii=False))
PY

git notes --ref="$NOTES_REF" add -f -F "$ENV_FILE" "$TREE"

echo >&2
echo "Attestation written to $NOTES_REF for filtered tree $TREE (HEAD $HEAD_SHA)." >&2
echo "Run \`make push\` to publish commits and the attestation note." >&2
