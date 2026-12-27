#!/bin/sh
# A module whose .gxi is a symlink to a file with another extension loses its submodules
#
# G=<path to graphix> sh t-resolver-interface-link-other-name.sh
#
# foo.gxi -> sigs/foo.v2 (or sigs/foo.gxi) declares `mod sub;`; foo.gx is a
# plain file with a body, and foo/sub.gx is where its submodule lives.
#
# expected: both --check runs exit 0: a submodule resolves beside the
#   implementation (foo.gx), whatever the interface's real name is
# observed:
#   foo.gxi exit 0
#   foo.v2  exit 1: module foo::sub could not be found ..
#           <dir>/sigs/foo/sub.gx or <dir>/sigs/foo/sub/mod.gx: no such file
G=${G:-graphix}
d=$(mktemp -d) && cd "$d" && mkdir foo sigs || exit 2
printf 'mod foo;\nfoo::sub::x\n' > main.gx
printf 'let y = 1;\n' > foo.gx
printf 'let x = 1;\n' > foo/sub.gx
for n in foo.gxi foo.v2; do
    printf 'mod sub;\n' > sigs/$n
    ln -sfn sigs/$n foo.gxi
    timeout -s KILL 60 "$G" --no-cache --check main.gx > out.txt 2>&1
    echo "$n exit $?: $(grep -v '^$' out.txt | tail -3 | tr '\n' ' ')"
done
cd / && rm -rf "$d"
