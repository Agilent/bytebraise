#!/usr/bin/env bash
set -euo pipefail

revision=a17e8093fd4d5ed7792df86af8d2d63803dc42a4
source=${BITBAKE_SOURCE:-https://github.com/openembedded/bitbake.git}
repo=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
checkout="$repo/target/bitbake"

if [[ -e "$checkout" ]]; then
    if [[ $(git -C "$checkout" rev-parse --verify HEAD 2>/dev/null) == "$revision" ]]; then
        printf '%s\n' "$checkout"
        exit
    fi
    printf 'Expected BitBake %s at %s\n' "$revision" "$checkout" >&2
    exit 1
fi

mkdir -p -- "$repo/target"
staging=$(mktemp -d "$repo/target/.bitbake.XXXXXX")
trap 'rm -rf -- "$staging"' EXIT

git clone --quiet --no-checkout -- "$source" "$staging/bitbake"
git -C "$staging/bitbake" checkout --quiet --detach "$revision"
mv -T -- "$staging/bitbake" "$checkout"
printf '%s\n' "$checkout"
