#!/bin/sh
# Title: PackData's walk of a bounded variable's tags is exponential in an alias DAG (no memo in type_abstract_tags)
# Command: GRAPHIX=/path/to/graphix sh d96-alias-dag-walk.sh     (one line per depth: seconds of --check)
# Expected: flat. Head: 22 0.6 s, 24 2 s, 26 7.8 s (x4 per two levels). Base (bound Data): 0.1 s throughout
G=${GRAPHIX:-graphix}
for n in 18 22 24 26; do
  d=$(mktemp -d)
  python3 - "$n" "$d" <<'PY'
import sys
n,d=int(sys.argv[1]),sys.argv[2]
L=["type I<'a> = Abstract<i64>; impl<'a> Cast for I<'a>;","type A0 = [`A0, `D0]; type B0 = [`B0, `C0];"]
L+=[f"type A{i} = [A{i-1}, B{i-1}]; type B{i} = [B{i-1}, A{i-1}];" for i in range(1,n)]
L.append(f"val f: fn<'a: A{n-1} + BOUND>(x: 'a) -> Result<bytes, `PackError(string)>;")
open(d+'/m.gxi','w').write('\n'.join(L))
open(d+'/m.gx','w').write("impl<'a> Cast for I<'a> {}; let u: I<`U> = I(1); let f = |x| pack::write_bytes([x, u])")
open(d+'/t.gx','w').write('mod m; m::f(`B0)')
PY
  sed -i "s/BOUND/${BOUND:-PackData}/" "$d/m.gxi"
  s=$(date +%s%N); "$G" --check "$d/t.gx"; r=$?; e=$(date +%s%N)
  echo "$n $(( (e-s)/1000000 )) ms exit $r"; rm -rf "$d"
done
