#!/usr/bin/env bash
#
# Compile the documentation of a published release and add it to that release.
#
# Usage: etc/release-docs.sh X.Y.Z        (run by .github/workflows/docs.yml, or by hand in a
#                                         checkout of the tag; see AGENTS.md)
#
# A release is published without its documentation: the documentation is compiled by Fuel,
# which must be built with the compiler the release is, and so upon the release itself — Fuel
# depends on Pyrocosm, which depends on Soundness. This script runs in a checkout of the
# release's tag, once such a Fuel is on the path: it compiles `soundness-docs-X.Y.Z.jar`
# (`release.docs` in build.mill), uploads it to the release as one more asset, checks the
# digest GitHub records for it, and adds its descriptor to the `ivy` branch beside the
# release's others.
#
# Environment:
#   GITHUB_TOKEN          a token which may write the repository's releases and its `ivy` branch
#   GITHUB_REPOSITORY     the repository, `propensive/soundness`
#   FUEL                  the `fuel` command (default: `fuel`, from the path)
#   RELEASE_DOCS_REF      a commit to take the documentation itself from (.jiku, doc,
#                         .pyrocosm/fuel, etc/fixtures), for text corrected or translated since
#                         the tag; the code compiled against is still the tag's (default: the tag)
#   RELEASE_DOCS_REPLACE  1 to replace documentation the release already has (default: refuse)
#   RELEASE_DRY_RUN       1 to compile and check everything, and upload nothing

set -euo pipefail
cd "$(git rev-parse --show-toplevel)"

note() { echo "release-docs: $*" >&2; }
fail() { note "$*"; exit 1; }

[[ $# -eq 1 && "$1" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || fail "usage: etc/release-docs.sh X.Y.Z"
VERSION=$1
REPO=${GITHUB_REPOSITORY:-propensive/soundness}
DRY_RUN=${RELEASE_DRY_RUN:-0}
ASSET="soundness-docs-$VERSION.jar"
DESCRIPTOR="soundness-docs-$VERSION.ivy.xml"

# The code is the release's: what is compiled against must be what was published.
tagged=$(git rev-parse --verify --quiet "refs/tags/$VERSION^{commit}") || fail "there is no tag $VERSION"
[[ "$(git rev-parse HEAD)" == "$tagged" ]] || fail "HEAD is not the commit tagged $VERSION"

# The documentation may be later than the code: only these paths are taken from the other commit.
docs_paths=(.jiku doc .pyrocosm/fuel etc/fixtures)
if [[ -n "${RELEASE_DOCS_REF:-}" ]]; then
  docs=$(git rev-parse --verify --quiet "$RELEASE_DOCS_REF^{commit}") || {
    git fetch --quiet origin "$RELEASE_DOCS_REF" || fail "could not fetch $RELEASE_DOCS_REF"
    docs=$(git rev-parse FETCH_HEAD)
  }
  # `restore` also removes what the other commit deleted, which `git checkout <commit> -- …` keeps.
  git restore --source="$docs" --staged --worktree -- "${docs_paths[@]}" ||
    fail "could not take the documentation from $docs"
  note "the documentation is taken from $docs; the code is the tag's"
fi

# The release is published already; its documentation is added once, unless told otherwise.
draft=$(gh release view "$VERSION" --repo "$REPO" --json isDraft --jq .isDraft 2>/dev/null) ||
  fail "$REPO has no release $VERSION: the documentation is added to a published release"
[[ "$draft" == false ]] || fail "the release $VERSION of $REPO is a draft"

if gh release view "$VERSION" --repo "$REPO" --json assets --jq '.assets[].name' | grep -qx "$ASSET"; then
  [[ "${RELEASE_DOCS_REPLACE:-0}" == 1 || "$DRY_RUN" == 1 ]] ||
    fail "the release $VERSION already has $ASSET; run again with RELEASE_DOCS_REPLACE=1 to replace it"
  note "the release $VERSION already has $ASSET, which is replaced"
fi

# Each target in a Mill of its own, as a part of the release is built: a daemon would keep the
# test assembly in its heap while `fuel compile` runs beside it.
export SOUNDNESS_RELEASE_VERSION=$VERSION
export FUEL_JAVA_OPTIONS=${FUEL_JAVA_OPTIONS:--Xmx10g}
for target in test.assembly release.docs; do
  note "building $target"
  ./mill --no-daemon "$target" || fail "building $target failed"
done

staged=out/release/docs.dest
[[ -f "$staged/$ASSET" && -f "$staged/$DESCRIPTOR" ]] ||
  fail "release.docs did not write $ASSET and $DESCRIPTOR into $staged"
digest=$(shasum -a 256 "$staged/$ASSET" | cut -d' ' -f1)
note "compiled $ASSET ($(wc -c < "$staged/$ASSET" | tr -d ' ') bytes, sha256:$digest)"

if [[ "$DRY_RUN" == 1 ]]; then
  note "dry run: nothing is uploaded"
  exit 0
fi

# `--clobber` makes a second attempt, and a replacement, the same request.
uploaded=0
for attempt in 1 2 3 4 5; do
  if gh release upload "$VERSION" --repo "$REPO" --clobber "$staged/$ASSET" >/dev/null; then uploaded=1; break; fi
  note "the upload failed (attempt $attempt of 5); trying again in $((attempt * 30))s"
  sleep $((attempt * 30))
done
[[ "$uploaded" == 1 ]] || fail "could not upload $ASSET to the release $VERSION"

# GitHub computes an asset's digest after the upload: wait for it, and compare.
got=""
for _ in $(seq 1 30); do
  got=$(gh api "repos/$REPO/releases/tags/$VERSION" \
    --jq ".assets[] | select(.name == \"$ASSET\") | .digest // \"\"" 2>/dev/null || true)
  [[ -z "$got" ]] || break
  sleep 10
done
[[ "$got" == "sha256:$digest" ]] ||
  fail "the release's $ASSET has the digest '$got', and the file compiled here sha256:$digest"
note "uploaded $ASSET to the release $VERSION, and its digest matches"

# The descriptor Coursier reads when crux uses the release as a repository: one file more in
# the version's directory of the `ivy` branch, beside those the release put there.
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
git clone --quiet --depth 1 --branch ivy "https://github.com/$REPO.git" "$dir" ||
  fail "could not clone the ivy branch"
[[ -d "$dir/$VERSION" ]] || fail "the ivy branch has no descriptors for $VERSION"
cp "$staged/$DESCRIPTOR" "$dir/$VERSION/"
git -C "$dir" add "$VERSION/$DESCRIPTOR"
if git -C "$dir" diff --cached --quiet; then
  note "the ivy branch already has $DESCRIPTOR"
else
  # On a runner, as the workflow's bot; by hand, as whoever runs it.
  identity=()
  [[ -z "${GITHUB_ACTIONS:-}" ]] || identity=(-c user.name="github-actions[bot]"
    -c user.email="41898282+github-actions[bot]@users.noreply.github.com")
  git -C "$dir" "${identity[@]}" commit --quiet -m "Descriptor of the documentation for $VERSION"
  git -C "$dir" -c credential.helper='!gh auth git-credential' push --quiet origin HEAD:ivy ||
    fail "pushing the ivy branch failed"
  note "added $DESCRIPTOR to the ivy branch"
fi
