# Title: a sealed signature over Result<'a, E> is refused by PackData where E holds an abstract type, though NoError keeps 'a from being an error
# Command: GRAPHIX=/path/to/graphix sh rev1228-17-pack-noerror-result-refused.sh
# Expected (and base): exit 0, prints bytes. No 'a: NoError can be an Error<..>, so the two members never share a stored form
# Head: "the implementation requires Result<'a, { at: Pos }> to be PackData, which the signature's bounds do not say"
d=$(mktemp -d)
cat > $d/m.gxi <<'G'
type Pos = Abstract<i64>;
impl Cast for Pos;
val save: fn<'a: NoError + PackData>(x: Result<'a, {at: Pos}>) -> Result<bytes, `PackError(string)>
G
printf 'impl Cast for Pos {};\nlet save = |x| pack::write_bytes(x)' > $d/m.gx
printf 'mod m;\nlet r = m::save(1);\nsys::exit(sys::time::after_idle(duration:100.ms, 0));\nr' > $d/t.gx
${GRAPHIX:-graphix} --no-cache $d/t.gx; echo "exit $?"; rm -rf $d
