#!/bin/sh
# A module's interface refuses a trait whose supertrait its own submodule declares
#
# G=<path to graphix> sh t-resolver-iface-submodule-supertrait.sh
#
# `mod inner;` comes first and inner declares `trait Base`; the module
# declares `trait Sub: inner::Base`.
#
# expected: all three --check runs exit 0
# observed:
#   no interface  exit 0
#   script        exit 0 (the same interface beside a root script)
#   module        exit 1: trait Sub: inner::Base is no trait in scope; a
#                 supertrait is declared before the trait that names it
G=${G:-graphix}
d=$(mktemp -d) && cd "$d" && mkdir m || exit 2
printf 'mod m;\nm::Sub::c(3)\n' > main.gx
printf 'trait Base { val b: fn(self) -> i64 };\nimpl Base for i64 { let b = |s| s + 1 }\n' | tee inner.gx > m/inner.gx
t() {
    name=$1; shift
    timeout -s KILL 60 "$G" --no-cache --check "$@" > out.txt 2>&1
    echo "$name exit $?: $(tail -1 out.txt)"
}
D='mod inner;\ntrait Sub: inner::Base { val c: fn(self) -> i64 };\n'
B='impl Sub for i64 { let c = |s| inner::Base::b(s) * 10 }'
printf "$D$B" > m.gx
t 'no interface' main.gx
printf "$B" > m.gx
printf "${D}impl Sub for i64;\n" > m.gxi
printf "$B;\nSub::c(3)\n" > s.gx
cp m.gxi s.gxi
t 'script' s.gx
t 'module' main.gx
cd / && rm -rf "$d"
