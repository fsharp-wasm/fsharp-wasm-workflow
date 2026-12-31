#!/usr/bin/env bash
# pack.sh — NuGet packages of the libraries: dist/nupkg/<PackageId>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview
#
# Nothing is published; a release (.github/workflows/release.yml) uploads what this makes.  Every project that says IsPackable is packed (a list kept by hand forgets one).  The packages of
# the family carry one version.  FSharp.Core is asked for at the lowest version the libraries work with, not the one of the SDK that packs them (found 2026-12-25 in fsharp-wasm-core).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist/nupkg"
VERSION="${1:-0.1.0-preview}"
rm -rf "$OUT"; mkdir -p "$OUT"
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:Version="$VERSION" -p:FSharpCoreImplicitPackageVersion=10.0.100 -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
