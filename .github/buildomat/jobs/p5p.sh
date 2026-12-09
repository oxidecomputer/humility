#!/bin/ksh
#:
#: name = "humility-p5p"
#: variety = "basic"
#: target = "helios-3.0"
#: rust_toolchain = "stable"
#: output_rules = [
#:   "=/out/humility.p5p",
#:   "=/out/humility.p5p.sha256",
#:   "=/out/humility",
#:   "=/out/humility.sha256",
#:   "=/out/humility-probeless",
#:   "=/out/humility-probeless.sha256",
#:   "=/out/omicron-humility-probeless.tar.gz",
#:   "=/out/omicron-humility-probeless.sha256.txt",
#: ]
#:
#: [[publish]]
#: series = "repo"
#: name = "humility.p5p"
#: from_output = "/out/humility.p5p"
#:
#: [[publish]]
#: series = "repo"
#: name = "humility.p5p.sha256"
#: from_output = "/out/humility.p5p.sha256"
#:
#: [[publish]]
#: series = "bin"
#: name = "humility"
#: from_output = "/out/humility"
#:
#: [[publish]]
#: series = "bin"
#: name = "humility.sha256"
#: from_output = "/out/humility.sha256"
#:
#: [[publish]]
#: series = "bin"
#: name = "humility-probeless"
#: from_output = "/out/humility-probeless"
#:
#: [[publish]]
#: series = "bin"
#: name = "humility-probeless.sha256"
#: from_output = "/out/humility-probeless.sha256"
#:
#: [[publish]]
#: series = "image"
#: name = "omicron-humility-probeless.tar.gz"
#: from_output = "/out/omicron-humility-probeless.tar.gz"
#:
#: [[publish]]
#: series = "image"
#: name = "omicron-humility-probeless.sha256.txt"
#: from_output = "/out/omicron-humility-probeless.sha256.txt"
#:

set -ex

#
# Disable incremental builds, as per ".github/workflows/ci.yaml":
#
export CARGO_INCREMENTAL=0

#
# Install the libraries that humility links against. These are required to
# build the binary, and must also be present so that `pkgdepend resolve` can
# map the binary's NEEDED libraries to the packages that provide them.
#
banner deps
need=(
	'/ooce/library/libusb-1'
	'/library/libftdi1'
)
PKG_SUCCESS_ON_NOP=1 pfexec pkg install -v "${need[@]}"
pkg list -v "${need[@]}"

cargo --version
rustc --version

#
# `cargo xtask package` builds the humility binaries (with and without probe
# support) and produces the p5p containing both.
#
banner package
ptime -m cargo xtask package

#
# Also package humility-probeless as an Omicron zone image. This is used to
# add Humility to the switch zone.
#
banner zone-package
ptime -m cargo xtask zone-package target/omicron

banner copy
pfexec mkdir -p /out
pfexec chown "$UID" /out
PKG_NAME="/out/humility.p5p"
mv pkg/packages/repo/*.p5p "$PKG_NAME"
digest -a sha256 "$PKG_NAME" > "$PKG_NAME.sha256"
for bin in humility humility-probeless; do
	cp "target/p5p/$bin" "/out/$bin"
	digest -a sha256 "/out/$bin" > "/out/$bin.sha256"
done

ZONE_PKG="/out/omicron-humility-probeless.tar.gz"
mv target/omicron/omicron-humility-probeless.tar.gz "$ZONE_PKG"
digest -a sha256 "$ZONE_PKG" > /out/omicron-humility-probeless.sha256.txt
