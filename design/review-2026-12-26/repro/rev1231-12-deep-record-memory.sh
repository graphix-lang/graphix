#!/bin/bash
# title: reading a stored chain of records that dropped a field takes memory by the square of its length: 30,000 records are killed at 8 GB
# command: GRAPHIX=<binary> [N=30000] ./04-deep-record-chain-memory.sh
# expected: as base, linear
# observed base: N=8000 0.5 s 237 MB ; N=20000 0.7 s 447 MB ; N=30000 0.9 s 624 MB, prints "read 29999"
# observed head: N=8000 1.0 s 1.3 GB ; N=20000 4.2 s 6.9 GB ; N=30000 killed at 8 GB
f=$(mktemp -p "$(dirname "$(realpath "$0")")" --suffix=.gx); trap 'rm -f $f' EXIT
cat > $f <<X
type Old = {next: [Old, null], v: i64, x: i64};
type New = {next: [New, null], v: i64};
type Err = [\`PackError(string), \`InvalidCast(string), sys::io::IOError, \`Eof];
let o: [Old, null] = array::fold(array::init(${N:-30000}, |i| i), null, |acc: [Old, null], i| -> [Old, null] {next: acc, v: i, x: i});
let b = pack::write_bytes(o)\$;
let r: Result<[New, null], Err> = pack::read(b);
let v0 = select r { error as _ => -1, null as _ => -2, {v, ..} => v };
println("read [v0], stored in [buffer::len(b)] bytes");
sys::exit(v0 ~ 0)
X
"$GRAPHIX" --no-cache $f; echo "exit=$?"
