#!/usr/bin/env python3
"""title: casting an array whose elements are of a generic type over a wide INLINE record now hashes the whole record type per element
command: GRAPHIX=<binary> ./04-inline-param-hash.py ; expected: as base ; observed: base 0.6 s, head 2.4 s (240 leaf fields, 100k elements);
         a NAMED record type as the parameter costs nothing extra"""
import os,subprocess,tempfile,time
big='{'+', '.join('f%02d: i64'%i for i in range(30))+'}'
for _ in range(3): big='{g0: %s, g1: %s}'%(big,big)
src='''type Opt<'a> = [`Some(i64), `Phantom('a), `None];
type U = [Array<[`Some(string), `Phantom(%s), `None]>, null];
let xs: Array<Opt<%s>> = array::init(100000, |i| -> Opt<%s> `Some(i));
let r = cast<U>(xs);
println("[is_err(r)]");
sys::exit(r ~ 0)'''%(big.replace('i64','string'),big,big)
with tempfile.NamedTemporaryFile('w',suffix='.gx') as f:
    f.write(src); f.flush(); t=time.time(); subprocess.run([os.environ['GRAPHIX'],'--no-cache',f.name]); print('%.2f s'%(time.time()-t))
