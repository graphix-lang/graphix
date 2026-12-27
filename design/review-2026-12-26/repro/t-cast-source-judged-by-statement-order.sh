#!/bin/bash
# t-cast: the check refuses a cast of a reference, or of an abstract type with
# no Cast implementation, only where the write that decides the source stands
# before the cast; the same two statements the other way round are accepted.
#
# command: t-cast-source-judged-by-statement-order.sh <path to graphix>
#
# expected: every program refused, as the last two (Ordered) are
# observed:
#   refused   let mut x = never(); x <- &1; cast<i64>(x)
#   accepted  let mut x = never(); let r = cast<i64>(x); x <- &1; r
#   refused   type W = Abstract<i64>; let mut x = never(); x <- W(1); cast<i64>(x)
#   accepted  type W = Abstract<i64>; let mut x = never(); let r = cast<i64>(x); x <- W(1); r
#   refused   let mut x = never(); x <- &1; x < x
#   refused   let mut x = never(); let r = x < x; x <- &1; r
# run, the accepted ones can only answer an InvalidCast.
f=$(mktemp --suffix=.gx)
trap 'rm -f "$f"' EXIT
while IFS= read -r p; do
    printf '%s\n' "$p" > "$f"
    if timeout -s KILL 60 "$1" --no-cache --no-netidx --check "$f" > /dev/null 2>&1
    then echo "accepted  $p"
    else echo "refused   $p"
    fi
done <<'P'
let mut x = never(); x <- &1; cast<i64>(x)
let mut x = never(); let r = cast<i64>(x); x <- &1; r
type W = Abstract<i64>; let mut x = never(); x <- W(1); cast<i64>(x)
type W = Abstract<i64>; let mut x = never(); let r = cast<i64>(x); x <- W(1); r
let mut x = never(); x <- &1; x < x
let mut x = never(); let r = x < x; x <- &1; r
P
