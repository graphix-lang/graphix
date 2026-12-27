#!/bin/sh
# A module's interface refuses a trait of the submodule it declares
#
# G=<path to graphix> sh c-ctx-iface-submodule-trait.sh
#
# `mod m;` is the interface's first item and m declares `trait Show`.
#
# expected: every --check exits 0, as the quantifier form, the same bound in a
#   module with no interface, and an interface naming a TYPE of m all do; or a
#   refusal that says the trait of a submodule cannot be named there
# observed:
#   sugar       exit 1: trait m::Show used as a type: a trait is a bound - write it
#               as a parameter's type (`fn(x: m::Show)`) or a quantifier's ..
#               (the interface says `val f: fn(x: m::Show) -> i64`)
#   quantifier  exit 0, and it runs
#   impl        exit 1: no trait `m::Show` in scope
#   no-iface    exit 0
#   script      exit 0 (prog.gx with the `sugar` interface, run as a script)
G=${G:-graphix}
d=$(mktemp -d) && cd "$d" && mkdir prog || exit 2
printf 'mod prog;\nprog::f(1)\n' > main.gx
printf 'trait Show { val show: fn(self) -> i64 };\nimpl Show for i64;\n' | tee m.gxi > prog/m.gxi
printf 'impl Show for i64 { let show = |s| s }\n' | tee m.gx > prog/m.gx
t() {
    name=$1; shift
    timeout -s KILL 60 "$G" --no-cache --check "$@" > out.txt 2>&1
    echo "$name exit $?: $(tail -1 out.txt)"
}
printf 'let f = |x| m::Show::show(x)\n' > prog.gx
printf 'mod m;\nval f: fn(x: m::Show) -> i64;\n' > prog.gxi
t sugar main.gx
t script prog.gx
printf "mod m;\nval f: fn<'a: m::Show>(x: 'a) -> i64;\n" > prog.gxi
t quantifier main.gx
printf 'mod m;\nimpl m::Show for string;\nval f: fn(x: i64) -> i64;\n' > prog.gxi
printf 'impl m::Show for string { let show = |s| 3 };\nlet f = |x| m::Show::show(x)\n' > prog.gx
t impl main.gx
rm prog.gxi
printf 'mod m;\nimpl m::Show for string { let show = |s| 3 };\nlet f = |x: m::Show| -> i64 m::Show::show(x)\n' > prog.gx
t no-iface main.gx
cd / && rm -rf "$d"
