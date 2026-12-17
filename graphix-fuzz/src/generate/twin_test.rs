use super::*;

/// Most twins with a quiet arm put the writing arm to sleep and then
/// select it again.
#[test]
fn quiet_twins_wake_the_writing_arm() {
    let mut rng = Rng::new(21);
    let (mut quiet, mut wakes) = (0, 0);
    for _ in 0..400 {
        let shape = gen_twin_shape(&mut rng);
        if !shape.module.contains("i64:0 => null") {
            continue;
        }
        quiet += 1;
        let zero: Vec<bool> = shape.epochs.iter().map(|e| e[0] == Lit::I64(0)).collect();
        wakes += zero.windows(2).any(|w| w[0] && !w[1]) as usize;
    }
    assert!(wakes * 100 >= quiet * 30, "{wakes} of {quiet} quiet twins wake");
}
