#!/usr/bin/env bash
# Compile the calling checkout; put Mill, simulator and coverage products on local disk.
set -euo pipefail
src=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
root=${LOWP_BUILD_ROOT:-/data/$(id -un)/lowp-arithmetic-build}
mkdir -p "$root"
exec 9>"$root/run.lock"
flock 9
mkdir -p "$root/snapshot/src"
cd "$root/snapshot"
# Keep the compiler and tests on exactly the same source snapshot even when
# development continues during a long simulation.
rsync -a --checksum --delete "$src/src/" src/
cp "$src/build.sc" "$src/.mill-version" .
export JAVA_HOME=${LOWP_JDK:-/usr/lib/jvm/java-11-openjdk-amd64}
export PATH="$JAVA_HOME/bin:${LOWP_VERILATOR:-/nfs/share/verilator}/bin:$PATH"
export COURSIER_REPOSITORIES=${COURSIER_REPOSITORIES:-https://repo1.maven.org/maven2}
unset VERILATOR_ROOT
java -version
verilator --version
# This Mill build caches forkEnv from PATH the first time. Refresh that one
# derived entry so an older development shell cannot select a different tool.
rm -f out/YunSuan/forkEnv.json
if (($# == 0)); then set -- 'yunsuan.vector.lowparith.*'; fi
exec "${LOWP_MILL:-mill}" -i -j 1 YunSuan.test.testOnly "$@"
