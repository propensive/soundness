#!/usr/bin/env bash
# Runs fume:  etc/ci/fume-run.sh <fume run arguments...>
#
# Every suite runs in a JVM of its own (`--fork`), in this directory and with this environment,
# through the user's own fume daemon, whose node is a leaf of the machine's one Pyrocosm hub. fume
# gives each suite's JVM a temporary directory of its own — its `java.io.tmpdir`, and `TMPDIR`
# for whatever it starts — and deletes it once the JVM has exited, however it ended, so nothing a
# suite forgets to delete outlives its run: five days of suites leaving their scratch directories
# behind had once put 56 GiB into the user's temporary directory (2026-10-08). It also enables
# native access for each suite's JVM, since guillotine's pseudo-terminals and enigmatic's cloaks
# call restricted methods of the foreign function API, which the JDK otherwise warns about.
#
# Each suite's JVM is also given the Vector API, which is an incubating module that a JVM offers
# only when it is asked to: without it, phalanx's loops would run their sequential kernels alone,
# and the vector ones would never be tested or measured. fume has no option for a suite's JVM,
# so the module is named in `JDK_JAVA_OPTIONS`, which every JVM started from here reads. Set
# `SOUNDNESS_SEQUENTIAL_SIMD` to leave it out, and so to run those loops' sequential kernels.
set -uo pipefail

if [ -z "${SOUNDNESS_SEQUENTIAL_SIMD:-}" ]; then
  export JDK_JAVA_OPTIONS="${JDK_JAVA_OPTIONS:+$JDK_JAVA_OPTIONS }--add-modules=jdk.incubator.vector"
fi

exec fume run --fork "$@"
