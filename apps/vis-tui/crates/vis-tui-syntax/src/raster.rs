//! The pixel pass of a projected scene triangle.

/// Fill pixels whose centers are inside the triangle and whose new closeness
/// is larger than the depth buffer value. Return true if a pixel changed.
/// Each vertex is `[x, y, closeness]`. `area` is the signed doubled area and
/// must not be zero. Both buffers must cover the given dimensions.
pub fn fill_triangle(
    pixels: &mut [u32],
    zbuf: &mut [f64],
    (width, height): (usize, usize),
    [[x0, y0, z0], [x1, y1, z1], [x2, y2, z2]]: [[f64; 3]; 3],
    area: f64,
    ink: u32,
) -> bool {
    if width == 0 || height == 0 {
        return false;
    }
    let left = min(min(x0, x1), x2).floor() as usize;
    let right = max(max(x0, x1), x2).ceil() as i64;
    let top = min(min(y0, y1), y2).floor() as usize;
    let bottom = max(max(y0, y1), y2).ceil() as i64;
    if right < 0 || bottom < 0 {
        return false;
    }
    let right = (right as usize).min(width - 1);
    let bottom = (bottom as usize).min(height - 1);
    let mut drawn = false;
    for py in top..=bottom {
        let cy = py as f64 + 0.5;
        for px in left..=right {
            let cx = px as f64 + 0.5;
            let l0 = ((x2 - x1) * (cy - y1) - (y2 - y1) * (cx - x1)) / area;
            let l1 = ((x0 - x2) * (cy - y2) - (y0 - y2) * (cx - x2)) / area;
            let l2 = 1.0 - l0 - l1;
            if l0 >= 0.0 && l1 >= 0.0 && l2 >= 0.0 {
                let i = px + py * width;
                let z = l0 * z0 + l1 * z1 + l2 * z2;
                if z > zbuf[i] {
                    zbuf[i] = z;
                    pixels[i] = ink;
                    drawn = true;
                }
            }
        }
    }
    drawn
}

// These min and max propagate NaN; f64::min and f64::max do not.
fn min(a: f64, b: f64) -> f64 {
    if a.is_nan() || b.is_nan() {
        f64::NAN
    } else {
        a.min(b)
    }
}
fn max(a: f64, b: f64) -> f64 {
    if a.is_nan() || b.is_nan() {
        f64::NAN
    } else {
        a.max(b)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn depth_decides_which_pixel_is_written() {
        let mut pixels = [0; 9];
        let mut depth = [0.0; 9];
        let tri = [[0.0, 0.0, 1.0], [2.0, 0.0, 1.0], [0.0, 2.0, 1.0]];
        assert!(fill_triangle(&mut pixels, &mut depth, (3, 3), tri, 4.0, 1));
        assert!(!fill_triangle(&mut pixels, &mut depth, (3, 3), tri, 4.0, 2));
        assert_eq!(pixels, [1, 1, 0, 1, 0, 0, 0, 0, 0]);
        assert_eq!(depth, [1.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0]);
    }
}
