#!/usr/bin/env bash
# Shared tag/VERSION gate for the release workflow.
# Usage: check-tag-version.sh <repo-or-dist-dir-with-VERSION> <tag like v1.2.3>
# Exits 0 only when the tag (minus the leading v) equals the VERSION file content.
set -eu

dir="$1"
raw_tag="$2"
case "$raw_tag" in
  v*) tag="${raw_tag#v}" ;;
  *)
    echo "tag $raw_tag is missing the leading v prefix; refusing to build release assets" >&2
    exit 1
    ;;
esac
version="$(tr -d '[:space:]' < "$dir/VERSION")"
if [ "$tag" != "$version" ]; then
  echo "tag $2 disagrees with VERSION ($version); refusing to build release assets" >&2
  exit 1
fi
echo "tag/version verified: $version"
