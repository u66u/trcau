#!/usr/bin/env bash
set -euo pipefail

rm -f traces.txt traces

gcc -O2 -g \
  -fno-omit-frame-pointer \
  -fno-optimize-sibling-calls \
  -fno-inline \
  -rdynamic \
  trace_capture.c simulate.c -ldl -o traces
: >traces.txt

for mode in \
  db1 db2 db3 db1 db2 \
  parse1 parse2 parse3 \
  alloc alloc \
  socket; do
  ./traces "$mode" >>traces.txt
done

cabal run TRCAU -- traces.txt
