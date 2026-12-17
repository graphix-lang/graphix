use super::*;

#[test]
fn surface_dimensions_fit_the_device() {
    for limit in [2048, 8192, 16384] {
        assert_eq!(surface_size(0, 0, limit), Size::new(1, 1));
        assert_eq!(surface_size(800, 600, limit), Size::new(800, 600));
        assert_eq!(
            surface_size(u32::MAX, 9000, limit),
            Size::new(limit, 9000.min(limit))
        );
        assert_eq!(
            surface_size(9000, u32::MAX, limit),
            Size::new(9000.min(limit), limit)
        );
    }
}
