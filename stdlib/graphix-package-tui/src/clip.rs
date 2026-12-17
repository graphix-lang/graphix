type Point = (f64, f64);

fn scale(a: f64, b: f64) -> f64 {
    let exponent = a.abs().max(b.abs()).to_bits() & (0x7ff << 52);
    f64::from_bits(exponent.max(1 << 52))
}

fn intersection(a: Point, b: Point, x: f64) -> Point {
    if x == a.0 {
        return a;
    }
    if x == b.0 {
        return b;
    }
    if a.1 == b.1 {
        return (x, a.1);
    }
    let sx = scale(a.0, b.0);
    let sy = scale(a.1, b.1);
    let (ax, ay, bx, by) = (a.0 / sx, a.1 / sy, b.0 / sx, b.1 / sy);
    let product = ax * by;
    let error = (-ax).mul_add(by, product);
    let determinant = ay.mul_add(bx, -product) + error;
    let y = (x / sx).mul_add(by - ay, determinant) / (bx - ax) * sy;
    (x, y)
}

fn clip_axis(
    a: &mut Point,
    b: &mut Point,
    original: [Point; 2],
    bounds: [f64; 2],
) -> bool {
    let [min, max] = bounds;
    if (a.0 < min && b.0 < min) || (a.0 > max && b.0 > max) {
        return false;
    }
    for p in [a, b] {
        if p.0 < min || p.0 > max {
            *p = intersection(original[0], original[1], p.0.clamp(min, max));
        }
    }
    true
}

pub(super) fn clip_line(
    mut a: Point,
    mut b: Point,
    x: [f64; 2],
    y: [f64; 2],
) -> Option<[Point; 2]> {
    if ![a.0, a.1, b.0, b.1, x[0], x[1], y[0], y[1]].iter().all(|v| v.is_finite())
        || x[0] >= x[1]
        || y[0] >= y[1]
    {
        return None;
    }
    let original = [(a.1, a.0), (b.1, b.0)];
    let endpoints = [a, b];
    if !clip_axis(&mut a, &mut b, endpoints, x) {
        return None;
    }
    let (mut a, mut b) = ((a.1, a.0), (b.1, b.0));
    if !clip_axis(&mut a, &mut b, original, y) {
        return None;
    }
    Some([(a.1.clamp(x[0], x[1]), a.0), (b.1.clamp(x[0], x[1]), b.0)])
}

#[cfg(test)]
#[path = "clip_test.rs"]
mod tests;
