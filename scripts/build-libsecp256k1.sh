#!/usr/bin/env bash
# Builds a static libsecp256k1 with the modules that the opam `secp256k1`
# binding needs, and installs it under the prefix given as $1.
#
# The binding includes secp256k1_recovery.h, secp256k1_extrakeys.h, and
# secp256k1_schnorrsig.h. Ubuntu 24.04's libsecp256k1 0.2.0 predates those
# headers, so CI builds a pinned release instead of using the system package.
set -euo pipefail

version=0.5.1
sha256=081f4730becba2715a6b0fd198fedd9e649a6caaa6a7d6d3cf0f9fa7483f2cf1
url="https://github.com/bitcoin-core/secp256k1/archive/refs/tags/v${version}.tar.gz"

prefix=${1:?usage: build-libsecp256k1.sh PREFIX}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

curl -fsSL -o "$work/secp256k1.tar.gz" "$url"
if command -v sha256sum >/dev/null 2>&1; then
  echo "$sha256  $work/secp256k1.tar.gz" | sha256sum -c -
else
  echo "$sha256  $work/secp256k1.tar.gz" | shasum -a 256 -c -
fi

tar -xzf "$work/secp256k1.tar.gz" -C "$work"
cd "$work/secp256k1-${version}"

cc=${CC:-cc}
cflags=(
  -O2 -fPIC -Iinclude -Isrc
  -DENABLE_MODULE_RECOVERY=1
  -DENABLE_MODULE_EXTRAKEYS=1
  -DENABLE_MODULE_SCHNORRSIG=1
  -DENABLE_MODULE_ECDH=1
)

"$cc" "${cflags[@]}" -c src/secp256k1.c -o secp256k1.o
"$cc" "${cflags[@]}" -c src/precomputed_ecmult.c -o precomputed_ecmult.o
"$cc" "${cflags[@]}" -c src/precomputed_ecmult_gen.c -o precomputed_ecmult_gen.o

mkdir -p "$prefix/lib/pkgconfig" "$prefix/include"
ar rcs "$prefix/lib/libsecp256k1.a" \
  secp256k1.o precomputed_ecmult.o precomputed_ecmult_gen.o
cp include/*.h "$prefix/include/"

cat >"$prefix/lib/pkgconfig/libsecp256k1.pc" <<EOF
prefix=$prefix
exec_prefix=\${prefix}
libdir=\${exec_prefix}/lib
includedir=\${prefix}/include

Name: libsecp256k1
Description: Optimized C library for EC operations on curve secp256k1
URL: https://github.com/bitcoin-core/secp256k1
Version: $version
Libs: -L\${libdir} -lsecp256k1
Cflags: -I\${includedir}
EOF

echo "installed libsecp256k1 $version in $prefix"
