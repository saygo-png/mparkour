#!/usr/bin/env bash
# Keeps what the flake checks need that cache.nixos.org doesn't have (miso,
# built natively) in DIR, for actions/cache.
#
#   nix-local-builds.sh save DIR CHECK...   what the CHECKs need, built if it isn't there
#   nix-local-builds.sh restore DIR         before building them
#
# A Nix store cache of the checks' inputs would be 4.6 GB, mostly GHC, which
# cache.nixos.org serves faster. So only these few paths are kept, as a
# `nix-store --export`; restoring fetches what they refer to from the
# substituters, then imports them.
set -euo pipefail

mode=$1 dir=$2
shift 2

case $mode in
save)
  inputs=()
  for check in "$@"; do
    nix build --no-link --print-build-logs ".#checks.x86_64-linux.$check.inputDerivation"
    drv=$(nix eval --raw ".#checks.x86_64-linux.$check.drvPath")
    mapfile -t -O "${#inputs[@]}" inputs < <(nix-store --query --references "$drv" | grep '\.drv$' | xargs nix-store --query --outputs)
  done
  local=()
  for path in $(printf '%s\n' "${inputs[@]}" | sort -u); do
    if [ -e "$path" ] && ! nix path-info --store https://cache.nixos.org "$path" &> /dev/null; then
      local+=("$path")
    fi
  done
  # DIR may hold an older cache, restored by a partial key match: start afresh.
  rm -rf "$dir"
  mkdir -p "$dir"
  if [ "${#local[@]}" -eq 0 ]; then
    exit
  fi
  # Dependencies first, the order `nix-store --import` needs.
  nix-store --query --requisites "${local[@]}" | grep -xF -f <(printf '%s\n' "${local[@]}") > "$dir/paths"
  nix-store --query --references "${local[@]}" | sort -u | grep -vxF -f "$dir/paths" > "$dir/references" || true
  xargs nix-store --export < "$dir/paths" | zstd -T0 -q -o "$dir/paths.nar.zst"
  echo "Saved $(wc -l < "$dir/paths") paths: $(du -h "$dir/paths.nar.zst" | cut -f1)"
  ;;
restore)
  if [ ! -f "$dir/paths.nar.zst" ]; then
    echo "Nothing to restore"
    exit
  fi
  # A cache from an older flake.lock can refer to paths no substituter has
  # any more: then the checks build everything themselves.
  if xargs --no-run-if-empty nix-store --realise < "$dir/references" > /dev/null; then
    zstd -dcq "$dir/paths.nar.zst" | nix-store --import > /dev/null
    echo "Restored $(wc -l < "$dir/paths") paths"
  else
    echo "Could not fetch what the cached paths refer to; not restoring them"
  fi
  ;;
*)
  echo "usage: $0 save|restore DIR [CHECK...]" >&2
  exit 1
  ;;
esac
