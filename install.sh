#!/bin/sh

set -eu

die() {
    printf '%s\n' "$1" >&2
    exit "${2-1}"
}

DESTDIR="${DESTDIR:-}"
PREFIX="${PREFIX:-"$DESTDIR/usr/local"}"
RELEASES_URL="https://github.com/pimalaya/unfog/releases"

binary=unfog
system=$(uname -s | tr [:upper:] [:lower:])
machine=$(uname -m | tr [:upper:] [:lower:])

case $system in
    msys*|mingw*|cygwin*|win*)
	target=x86_64-windows
	binary=unfog.exe;;

    linux|freebsd)
	case $machine in
	    x86_64) target=x86_64-linux;;
	    x86|i386|i686) target=i686-linux;;
	    arm64|aarch64) target=aarch64-linux;;
	    armv6l) target=armv6l-linux;;
	    armv7l) target=armv7l-linux;;
	    *) die "Unsupported machine $machine for system $system";;
	esac;;

    darwin)
	case $machine in
	    x86_64) target=x86_64-darwin;;
	    arm64|aarch64) target=aarch64-darwin;;
	    *) die "Unsupported machine $machine for system $system";;
	esac;;

    *)
	die "Unsupported system $system";;
esac

tmpdir=$(mktemp -d) || die "Cannot create temporary directory"
trap "rm -rf $tmpdir" EXIT

echo "Downloading latest $system release…"
curl -fsSLo "$tmpdir/unfog.tgz" \
     "$RELEASES_URL/latest/download/unfog.$target.tgz"

echo "Installing binary…"
tar -xzf "$tmpdir/unfog.tgz" -C "$tmpdir"

mkdir -p "$PREFIX/bin"
cp -f -- "$tmpdir/$binary" "$PREFIX/bin/$binary"

sample=share/doc/unfog/config.sample.toml

if [ -f "$tmpdir/$sample" ]; then
    echo "Installing sample configuration…"
    mkdir -p "$PREFIX/share/doc/unfog"
    cp -f -- "$tmpdir/$sample" "$PREFIX/$sample"
fi

die "$("$PREFIX/bin/$binary" --version) installed!" 0
