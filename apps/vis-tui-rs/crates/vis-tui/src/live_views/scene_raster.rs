//! Camera projection and shaded triangles for scene half-block cells.
use super::{
    layout::{self, Body, DEFAULT_FG, Row},
    model::{flag, items, text},
    paint::NO,
    scene_motion, schema,
};
use serde_json::Value;

const MAX_ROWS: usize = 20;
type Point = [f64; 3];
fn number(scene: &Value, k: &str) -> f64 {
    scene[k]
        .as_f64()
        .or_else(|| schema::number("scene", k))
        .unwrap_or_default()
}
fn dimensions(scene: &Value) -> (f64, f64) {
    (
        number(scene, "width").max(f64::MIN_POSITIVE),
        number(scene, "height").max(f64::MIN_POSITIVE),
    )
}
pub fn size(scene: &Value, cols: usize, max_rows: usize) -> (usize, usize) {
    let (w, h) = dimensions(scene);
    let cols = cols.max(1);
    let aspect = h / w;
    let ideal = ((cols as f64) * aspect / 2.0).round() as usize;
    let rows = ideal.min(max_rows).max(1);
    let width = if rows < ideal {
        ((2.0 * rows as f64 / aspect).round() as usize).clamp(1, cols)
    } else {
        cols
    };
    (width, 2 * rows)
}
fn rgb(v: &Value, fallback: u32) -> u32 {
    text(v)
        .strip_prefix('#')
        .filter(|s| s.len() == 6)
        .and_then(|s| u32::from_str_radix(s, 16).ok())
        .unwrap_or(fallback)
}
fn shade(c: u32, k: f64) -> u32 {
    let k = k.clamp(0.0, 1.0);
    [16, 8, 0]
        .into_iter()
        .map(|s| ((k * f64::from((c >> s) & 255)).round() as u32) << s)
        .sum()
}
fn xyz(v: &Value) -> Point {
    std::array::from_fn(|i| v[i].as_f64().unwrap_or_default())
}
fn cross(u: Point, v: Point) -> Point {
    [
        u[1] * v[2] - u[2] * v[1],
        u[2] * v[0] - u[0] * v[2],
        u[0] * v[1] - u[1] * v[0],
    ]
}
fn dot(u: Point, v: Point) -> f64 {
    u[0] * v[0] + u[1] * v[1] + u[2] * v[2]
}
fn difference(u: Point, v: Point) -> Point {
    std::array::from_fn(|i| u[i] - v[i])
}
fn rotation(pose: scene_motion::Pose) -> [Point; 3] {
    let (sa, ca) = pose[3].to_radians().sin_cos();
    let (sb, cb) = pose[4].to_radians().sin_cos();
    let (sc, cc) = pose[5].to_radians().sin_cos();
    [
        [cc * cb, cc * sb * sa - sc * ca, cc * sb * ca + sc * sa],
        [sc * cb, sc * sb * sa + cc * ca, sc * sb * ca - cc * sa],
        [-sb, cb * sa, cb * ca],
    ]
    .map(|r| r.map(|v| v * pose[6]))
}
fn mesh<'a>(scene: &'a Value, id: &str) -> Option<(&'a Value, &'a Value)> {
    if let Some(m) = items(&scene["meshes"]).iter().find(|m| m["id"] == id) {
        return Some((&m["vertices"], &m["faces"]));
    }
    items(&schema::definition("scene_builtin_mesh")["oneOf"])
        .iter()
        .find(|m| m["const"] == id)
        .map(|m| (&m["x-vis-vertices"], &m["x-vis-faces"]))
}
struct Picture {
    pixels: Vec<u32>,
    depth: Vec<f64>,
    width: usize,
    height: usize,
}
impl Picture {
    fn set(&mut self, x: isize, y: isize, z: f64, ink: u32) -> bool {
        if x < 0 || y < 0 || x as usize >= self.width || y as usize >= self.height {
            return false;
        }
        let i = x as usize + y as usize * self.width;
        if z > self.depth[i] {
            self.depth[i] = z;
            self.pixels[i] = ink;
            true
        } else {
            false
        }
    }
    fn triangle(&mut self, [a, b, c]: [Point; 3], area: f64, ink: u32) -> bool {
        let [x0, y0, z0] = a;
        let [x1, y1, z1] = b;
        let [x2, y2, z2] = c;
        let left = x0.min(x1).min(x2).floor().max(0.0) as isize;
        let right = x0.max(x1).max(x2).ceil().min(self.width as f64 - 1.0) as isize;
        let top = y0.min(y1).min(y2).floor().max(0.0) as isize;
        let bottom = y0.max(y1).max(y2).ceil().min(self.height as f64 - 1.0) as isize;
        let mut drawn = false;
        for y in top..=bottom {
            let cy = y as f64 + 0.5;
            for x in left..=right {
                let cx = x as f64 + 0.5;
                let a = ((x2 - x1) * (cy - y1) - (y2 - y1) * (cx - x1)) / area;
                let b = ((x0 - x2) * (cy - y2) - (y0 - y2) * (cx - x2)) / area;
                let c = 1.0 - a - b;
                if a >= 0.0 && b >= 0.0 && c >= 0.0 {
                    drawn |= self.set(x, y, a * z0 + b * z1 + c * z2, ink);
                }
            }
        }
        drawn
    }
}

/// Draw a wire scene into packed RGB pixels in row order.
pub fn raster(scene: &Value, pw: usize, ph: usize) -> Vec<u32> {
    let mut image = Picture {
        pixels: vec![rgb(&scene["background"], 0x0b0e14); pw * ph],
        depth: vec![f64::NEG_INFINITY; pw * ph],
        width: pw,
        height: ph,
    };
    let (w, h) = dimensions(scene);
    let fov = number(scene, "fov");
    let ortho = fov <= 0.0;
    let sx = pw as f64 / w;
    let sy = ph as f64 / h;
    let dist = if ortho {
        0.0
    } else {
        (h / 2.0) / (fov.to_radians() / 2.0).tan()
    };
    let project = |[x, y, z]: Point| -> Option<Point> {
        if ortho {
            return (z.abs() < 100.0 * w.max(h)).then_some([x * sx, (h - y) * sy, z]);
        }
        let d = dist - z;
        let k = dist / d;
        (d > dist / 100.0 && d < dist * 100.0).then_some([
            (w / 2.0 + (x - w / 2.0) * k) * sx,
            (h / 2.0 - (y - h / 2.0) * k) * sy,
            1.0 / d,
        ])
    };
    let light = &schema::component("scene")["x-vis-light"];
    let ambient = light["ambient"].as_f64().unwrap_or_default();
    let diffuse = light["diffuse"].as_f64().unwrap_or_default();
    let direction = xyz(&light["direction"]);
    for object in items(&scene["objects"]) {
        let name = object["mesh"]
            .as_str()
            .or_else(|| {
                schema::definition("scene_object")["properties"]["mesh"]["default"].as_str()
            })
            .unwrap_or_default();
        let Some((vertices, faces)) = mesh(scene, name) else {
            continue;
        };
        let pose = scene_motion::pose(object);
        let m = rotation(pose);
        let mut pos = [pose[0], pose[1], pose[2]];
        if flag(&scene["is_wrapping"]) {
            pos[0] = pos[0].rem_euclid(w);
            pos[1] = pos[1].rem_euclid(h);
        }
        let world: Vec<_> = items(vertices)
            .iter()
            .map(|v| {
                let v = xyz(v);
                std::array::from_fn(|i| pos[i] + m[i][0] * v[0] + m[i][1] * v[1] + m[i][2] * v[2])
            })
            .collect();
        let base = rgb(&object["color"], 0xcccccc);
        let emit = flag(&object["is_emissive"]);
        let ink = |lit: f64| {
            if emit {
                base
            } else {
                shade(base, ambient + diffuse * lit.max(0.0))
            }
        };
        let mut facing = false;
        let mut drawn = false;
        for face in items(faces) {
            let vertex = |i: usize| world.get(face[i].as_u64()? as usize).copied();
            let (Some(a), Some(b), Some(c)) = (vertex(0), vertex(1), vertex(2)) else {
                continue;
            };
            let (Some(pa), Some(pb), Some(pc)) = (project(a), project(b), project(c)) else {
                continue;
            };
            let area = (pb[0] - pa[0]) * (pc[1] - pa[1]) - (pb[1] - pa[1]) * (pc[0] - pa[0]);
            if area >= 0.0 {
                continue;
            }
            facing = true;
            let normal = cross(difference(b, a), difference(c, a));
            let len = dot(normal, normal).sqrt();
            let lit = if len > 0.0 {
                dot(normal, direction) / len
            } else {
                0.0
            };
            drawn |= image.triangle([pa, pb, pc], area, ink(lit));
        }
        if facing
            && !drawn
            && let Some([x, y, z]) = project(pos)
        {
            image.set(x.floor() as isize, y.floor() as isize, z, ink(direction[2]));
        }
    }
    image.pixels
}

pub fn rows(id: &str, node: &Value, cols: usize) -> Vec<Row> {
    let (w, h) = size(node, cols, MAX_ROWS);
    let pixels = raster(node, w, h);
    (0..h / 2)
        .map(|row| Row {
            indent: cols.saturating_sub(w) / 2,
            body: Body::Scene(pixels[2 * row * w..2 * (row + 1) * w].to_vec()),
            ..layout::plain(id, "", DEFAULT_FG, NO)
        })
        .collect()
}
