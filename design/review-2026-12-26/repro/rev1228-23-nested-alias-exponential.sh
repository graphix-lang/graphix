#!/bin/sh
# Nested aliases checked against a constructor-application union double per level.
# Run:      GRAPHIX=<gx> sh rev1228-23-nested-alias-exponential.sh
# Expected: about 0.05 s at every depth (base and old)
# Head:     0.18 s at 14, 0.6 s at 16, 2 s at 18, 8 s at 20
G=${GRAPHIX:-graphix}; D=$(mktemp -d)
for n in 14 16 18 20; do
  { echo "type L<'a> = Array<'a>;";
    p="'e"; a="i64"; i=0
    while [ $i -lt $n ]; do p="Option<'c<$p>>"; a="Option<L<$a>>"; i=$((i+1)); done
    echo "let f = 'c: Collection, 'e: Any |x: $p| 0; let v: $a = never(); f(v)"; } > $D/$n.gx
  s=$(date +%s%N); $G --check $D/$n.gx >/dev/null 2>&1; r=$?; e=$(date +%s%N)
  echo "depth $n exit=$r $(( (e - s) / 1000000 )) ms"
done
rm -r $D
