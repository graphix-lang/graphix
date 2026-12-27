#!/bin/sh
# The shell ignores an interface beside a symlinked root script
#
# G=<path to graphix> sh t-resolver-root-link-gxi-ignored.sh
#
# proj/main.gx -> ../real/main.gx (`let x = 1; x + 1`), and an interface
# `val x: string` that the script does not satisfy.
#
# expected: `beside link` is refused, as RootFile::load does given the link
#   (".. is no interface: the module is .., and its interface goes beside it")
#   and as a module laid out the same way is (`module`)
# observed:
#   beside file  exit 1: type mismatch string does not contain i64
#   beside link  exit 0, nothing said
#   module       exit 1: <dir>/proj/m.gxi is no interface: the module is
#                <dir>/real/m.gx, and its interface goes beside it
G=${G:-graphix}
d=$(mktemp -d) && cd "$d" && mkdir proj real || exit 2
printf 'let x = 1;\nx + 1\n' > real/main.gx
ln -s ../real/main.gx proj/main.gx
t() {
    name=$1; shift
    timeout -s KILL 60 "$G" --no-cache --check "$@" > out.txt 2>&1
    echo "$name exit $?: $(tail -1 out.txt)"
}
printf 'val x: string\n' > real/main.gxi
t 'beside file' proj/main.gx
mv real/main.gxi proj/main.gxi
t 'beside link' proj/main.gx
printf 'let x = 1;\n' > real/m.gx
ln -s ../real/m.gx proj/m.gx
printf 'val x: string\n' > proj/m.gxi
printf 'mod m;\nm::x\n' > proj/user.gx
t 'module' proj/user.gx
cd / && rm -rf "$d"
