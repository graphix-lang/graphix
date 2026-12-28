#!/bin/bash
# Two fixtures beside each other take one port in turn.
# Command: fix27-a-06-tcp-test-ports.sh GRAPHIX_TESTS_BINARY
#   (the --lib test binary of graphix-tests; run in stdlib/graphix-tests)
# Expected: every run passes, as with the usual port range.
# Observed: with 41 ports to hand out, 13 of 15 runs fail.
exec unshare -rn bash -c '
  ip link set lo up
  echo "40000 40040" > /proc/sys/net/ipv4/ip_local_port_range
  for i in $(seq 15); do
    timeout 100 "$1" lib_tests::tcp::tcp_serve_deleted lib_tests::tcp::tcp_serve_handed_on_stream |
      grep -E "^test result"
  done' _ "$1"
