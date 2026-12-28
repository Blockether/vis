//! The fast paths of the speech engine against plain ones: packed int8 products, the float loops of the GigaAM encoder
//! and a small GigaAM model with random weights. Each test runs every table that this CPU supports.

use super::*;
use std::sync::atomic::{AtomicU32, Ordering};

/// `tstt_panels` in `c/src/panels.h`.
#[repr(C)]
struct Panels {
    name: *const c_char,
    mr: c_int,
    min_rows: c_int,
    wait: c_int,
    x_bytes: unsafe extern "C" fn(c_int) -> usize,
    w_bytes: unsafe extern "C" fn(c_int) -> usize,
    pack_x: unsafe extern "C" fn(*const i8, c_int, c_int, *mut c_void),
    pack_w: unsafe extern "C" fn(*const i8, c_int, c_int, *mut c_void),
    product:
        unsafe extern "C" fn(*const c_void, c_int, *const c_void, c_int, c_int, *mut i32, c_int),
    finish: unsafe extern "C" fn(*const i32, c_int, *const f32, *const f32, f32, *mut f32),
}

/// `mat_t` in `c/src/internal.h`.
#[repr(C)]
struct Matrix {
    n: c_int,
    k: c_int,
    group: c_int,
    floats: *const f32,
    bytes: *const i8,
    scales: *const f32,
    halves: *const u16,
    sums: *const i32,
    panels: *const i8,
}

/// The start of `tstt_kernels` in `c/src/internal.h`.
#[repr(C)]
struct Kernels {
    name: *const c_char,
    gemm_f32: *const c_void,
    gemm_q8: unsafe extern "C" fn(
        *const Matrix,
        *const f32,
        *const i8,
        *const f32,
        c_int,
        *mut f32,
        c_int,
        c_int,
    ),
}

type InPlace = unsafe extern "C" fn(*mut f32, usize);
type OneInput = unsafe extern "C" fn(*mut f32, *const f32, usize);
type TwoInputs = unsafe extern "C" fn(*mut f32, *const f32, *const f32, usize);

/// `giga_loops` in `c/src/giga_loops.h`.
#[repr(C)]
struct Loops {
    name: *const c_char,
    group: c_int,
    mel: unsafe extern "C" fn(
        *const f32,
        *const f32,
        *const f32,
        *const f32,
        c_int,
        c_int,
        *mut f32,
    ),
    conv1: unsafe extern "C" fn(*const f32, c_int, *const f32, *const f32, *mut f32),
    swish_r: InPlace,
    swish_l: InPlace,
    gate: OneInput,
    swish_gate: TwoInputs,
    scale_add: unsafe extern "C" fn(*mut f32, *const f32, f32, usize),
    mul_add: TwoInputs,
    add_rows: unsafe extern "C" fn(*mut f32, *const f32, c_int, usize, usize),
    rope: unsafe extern "C" fn(*mut f32, *const f32, *const f32, c_int),
    rms: TwoInputs,
    layer_out: unsafe extern "C" fn(*mut f32, *const f32, *const f32, *const f32, usize),
    pack: unsafe extern "C" fn(*const f32, usize, c_int, c_int, *mut f32),
    scores: unsafe extern "C" fn(*const f32, c_int, *const f32, c_int, *mut f32),
    softmax: unsafe extern "C" fn(*mut f32, c_int, *const c_int),
    mix: unsafe extern "C" fn(*const f32, c_int, *const f32, usize, *mut f32),
    argmax: unsafe extern "C" fn(*const f32, c_int) -> c_int,
    product4: Option<unsafe extern "C" fn(*const f32, *const f32, c_int, *mut f32)>,
}

unsafe extern "C" {
    fn tstt_kernel_tables(out: *mut *const Kernels, cap: c_int) -> c_int;
    fn tstt_panel_tables(out: *mut *const Panels, cap: c_int) -> c_int;
    fn tstt_giga_loop_tables(out: *mut *const Loops, cap: c_int) -> c_int;
    fn tstt_load_ex(path: *const c_char, flags: c_int) -> *mut RawModel;
    fn tstt_pool_new(threads: c_int) -> *mut c_void;
    fn tstt_pool_free(pool: *mut c_void);
    fn tstt_pool_run(
        pool: *mut c_void,
        tasks: c_int,
        task: unsafe extern "C" fn(*mut c_void, c_int, c_int),
        job: *mut c_void,
    );
}

fn tables<T>(list: unsafe extern "C" fn(*mut *const T, c_int) -> c_int) -> Vec<&'static T> {
    let mut found = [std::ptr::null(); 8];
    // SAFETY: the list writes at most 8 pointers to static tables.
    let n = unsafe { list(found.as_mut_ptr(), 8) };
    // SAFETY: as above.
    found[..n as usize]
        .iter()
        .map(|t| unsafe { &**t })
        .collect()
}

fn name(raw: *const c_char) -> &'static str {
    // SAFETY: the tables hold static C strings.
    unsafe { CStr::from_ptr(raw) }.to_str().unwrap()
}

/// xorshift64
struct Random(u64);

impl Random {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0 >> 11
    }

    fn float(&mut self, size: f32) -> f32 {
        ((self.next() % (1 << 24)) as f32 / (1 << 23) as f32 - 1.) * size
    }

    fn floats(&mut self, n: usize, size: f32) -> Vec<f32> {
        (0..n).map(|_| self.float(size)).collect()
    }

    /// -127 to 127
    fn byte(&mut self) -> i8 {
        ((self.next() % 255) as i32 - 127) as i8
    }

    /// Now and then only the smallest and the largest value.
    fn bytes(&mut self, n: usize) -> Vec<i8> {
        if self.next().is_multiple_of(3) {
            let ends = [-127, 127];
            (0..n).map(|_| ends[self.next() as usize % 2]).collect()
        } else {
            (0..n).map(|_| self.byte()).collect()
        }
    }
}

/// Memory that starts at a multiple of 128 bytes.
#[repr(C, align(128))]
#[derive(Clone)]
struct Line([u8; 128]);

/// Memory of a given size with marked bytes behind it.
struct Guarded {
    lines: Vec<Line>,
    size: usize,
}

impl Guarded {
    const MARK: u8 = 0xa5;

    fn new(size: usize) -> Self {
        let lines = vec![Line([Self::MARK; 128]); size.div_ceil(128) + 32];
        Self { lines, size }
    }

    fn start(&mut self) -> *mut u8 {
        self.lines.as_mut_ptr().cast()
    }

    fn intact(&self) -> bool {
        let bytes = self.lines.iter().flat_map(|line| line.0);
        bytes.skip(self.size).all(|b| b == Self::MARK)
    }
}

#[test]
fn packed_products_are_exact() {
    let mut random = Random(88_172_645_463_325_252);
    for table in tables(tstt_panel_tables) {
        let table_name = name(table.name);
        let mr = table.mr as usize;
        for k in [16, 48, 320, 1024, 1280, 4096] {
            for npan in 1..=5 {
                let rows_tested: Vec<usize> = if k > 320 {
                    vec![1, mr, 2 * mr + 1]
                } else {
                    (1..=2 * mr + 1).collect()
                };
                for rows in rows_tested {
                    check_product(table, table_name, rows, npan, k, &mut random);
                }
            }
        }
    }
}

fn check_product(
    table: &Panels,
    table_name: &str,
    rows: usize,
    npan: usize,
    k: usize,
    random: &mut Random,
) {
    let mr = table.mr as usize;
    let cols = 16 * npan;
    let stride = cols + 3;
    let (x, w) = (random.bytes(rows * k), random.bytes(cols * k));
    // SAFETY: the table functions get the sizes that panels.h asks for.
    let (x_bytes, w_bytes) = unsafe { ((table.x_bytes)(k as c_int), (table.w_bytes)(k as c_int)) };
    assert!(x_bytes.is_multiple_of(64) && w_bytes.is_multiple_of(64));
    let mut packed_x = Guarded::new(rows.div_ceil(mr) * x_bytes);
    let mut packed_w = Guarded::new(npan * w_bytes);
    let mut out = vec![0x5a5a_5a5a; rows * stride];
    // SAFETY: as above.
    unsafe {
        for (p, panel) in x.chunks(mr * k).enumerate() {
            let to = packed_x.start().add(p * x_bytes);
            let n = (panel.len() / k) as c_int;
            (table.pack_x)(panel.as_ptr(), n, k as c_int, to.cast());
        }
        (table.pack_w)(
            w.as_ptr(),
            npan as c_int,
            k as c_int,
            packed_w.start().cast(),
        );
        (table.product)(
            packed_x.start().cast(),
            rows as c_int,
            packed_w.start().cast(),
            npan as c_int,
            k as c_int,
            out.as_mut_ptr(),
            stride as c_int,
        );
    }
    assert!(
        packed_x.intact() && packed_w.intact(),
        "{table_name}: rows {rows}, panels {npan}, K {k} writes past a panel"
    );
    for (r, line) in out.chunks(stride).enumerate() {
        for (c, &got) in line.iter().enumerate() {
            let want = if c < cols {
                x[r * k..][..k]
                    .iter()
                    .zip(&w[c * k..][..k])
                    .map(|(&a, &b)| i32::from(a) * i32::from(b))
                    .sum()
            } else {
                0x5a5a_5a5a
            };
            assert_eq!(
                got, want,
                "{table_name}: rows {rows}, panels {npan}, K {k}, at {r}, {c}"
            );
        }
    }
    let (scale, bias) = (random.floats(16, 0.01), random.floats(16, 1.));
    let mut y = [0f32; 16];
    // SAFETY: 16 sums, scales, biases and outputs.
    unsafe {
        (table.finish)(
            out.as_ptr(),
            16,
            scale.as_ptr(),
            bias.as_ptr(),
            0.37,
            y.as_mut_ptr(),
        );
    }
    for i in 0..16 {
        let want = (out[i] as f32 * scale[i]).mul_add(0.37, bias[i]);
        assert_eq!(y[i].to_bits(), want.to_bits(), "{table_name}: finish {i}");
    }
}

type Results = Vec<(&'static str, Vec<f32>)>;

#[test]
fn products_without_panels_match_in_every_table() {
    const N: usize = 40;
    let mut random = Random(31);
    for k in [16, 48, 320, 1024, 1280, 4096] {
        let (x, w) = (random.bytes(70 * k), random.bytes(N * k));
        let (scale, bias) = (random.floats(N, 0.01), random.floats(N, 1.));
        let row_scale = random.floats(70, 1.);
        let matrix = Matrix {
            n: N as c_int,
            k: k as c_int,
            group: k as c_int,
            floats: std::ptr::null(),
            bytes: w.as_ptr(),
            scales: scale.as_ptr(),
            halves: std::ptr::null(),
            sums: std::ptr::null(),
            panels: std::ptr::null(),
        };
        let want: Vec<f64> = (0..70 * N)
            .map(|at| {
                let (r, c) = (at / N, at % N);
                let pairs = x[r * k..][..k].iter().zip(&w[c * k..][..k]);
                let sum: i32 = pairs.map(|(&a, &b)| i32::from(a) * i32::from(b)).sum();
                f64::from(sum) * f64::from(scale[c]) * f64::from(row_scale[r]) + f64::from(bias[c])
            })
            .collect();
        for table in tables(tstt_kernel_tables) {
            for (rows, first) in [(1, 0), (3, 0), (7, 16), (8, 0), (9, 16), (23, 0), (70, 16)] {
                let mut y = vec![7f32; rows * N];
                // SAFETY: the matrix, the rows and the output have the sizes that internal.h asks for.
                unsafe {
                    (table.gemm_q8)(
                        &raw const matrix,
                        bias.as_ptr(),
                        x.as_ptr(),
                        row_scale.as_ptr(),
                        rows as c_int,
                        y.as_mut_ptr(),
                        first,
                        N as c_int,
                    );
                }
                for (at, &got) in y.iter().enumerate() {
                    let want = if at % N < first as usize {
                        7.
                    } else {
                        want[at]
                    };
                    assert!(
                        (f64::from(got) - want).abs() <= 1e-6 * (want.abs() + 1.),
                        "{}: K {k}, rows {rows}, at {at}: {got} is not {want}",
                        name(table.name)
                    );
                }
            }
        }
    }
}

/// The width of the rows in the tests of the loops.
const WIDTH: usize = 320;

/// The inputs of the loops.
struct Inputs {
    x: Vec<f32>,
    y: Vec<f32>,
    g: Vec<f32>,
    w: Vec<f32>,
    audio: Vec<f32>,
    window: Vec<f32>,
    dft: Vec<f32>,
    bank: Vec<f32>,
    query: Vec<f32>,
    key: Vec<f32>,
    value: Vec<f32>,
    /// The first key of each query.
    begin: [c_int; 16],
}

/// The attention inputs are one head with 20 keys and 13 queries, as in a live chunk whose later queries do not see
/// the first keys.
const QUERIES: usize = 13;
const KEYS: usize = 20;
const QUERY_STRIDE: usize = 70;
const VALUE_STRIDE: usize = 80;

fn inputs() -> Inputs {
    let mut r = Random(1_234_567);
    Inputs {
        x: r.floats(WIDTH, 6.),
        y: r.floats(WIDTH, 3.),
        g: r.floats(WIDTH, 9.),
        w: r.floats(5 * WIDTH, 1.),
        audio: r.floats(320 + 2 * 160, 0.5),
        window: r.floats(320, 1.),
        dft: r.floats(320 * 384, 1.),
        bank: r.floats(161 * 64, 1.).iter().map(|v| v.abs()).collect(),
        query: r.floats(QUERIES * QUERY_STRIDE, 1.),
        key: r.floats(KEYS * 64, 0.4),
        value: r.floats(KEYS * VALUE_STRIDE, 2.),
        begin: std::array::from_fn(|t| (t.min(QUERIES - 1) as c_int - 5).max(0)),
    }
}

/// The length of the row that `argmax` reads.
const ROW: usize = 1213;

/// Every result of one table, by loop name.
fn results(f: &Loops, inputs: &Inputs) -> Results {
    let Inputs { x, y, g, w, .. } = inputs;
    let n = WIDTH;
    let mut out = Vec::new();
    let mut run = |name, start: &[f32], call: &dyn Fn(*mut f32)| {
        let mut to = start.to_vec();
        call(to.as_mut_ptr());
        out.push((name, to));
    };
    // SAFETY: each call gets the lengths that giga_loops.h asks for.
    unsafe {
        run("swish_r", x, &|to| (f.swish_r)(to, n));
        run("swish_l", x, &|to| (f.swish_l)(to, n));
        run("gate", x, &|to| (f.gate)(to, g.as_ptr(), n));
        run("swish_gate", x, &|to| {
            (f.swish_gate)(to, y.as_ptr(), g.as_ptr(), n);
        });
        run("scale_add", x, &|to| (f.scale_add)(to, y.as_ptr(), 0.3, n));
        run("mul_add", x, &|to| {
            (f.mul_add)(to, y.as_ptr(), g.as_ptr(), n);
        });
        run("add_rows", x, &|to| (f.add_rows)(to, w.as_ptr(), 5, n, n));
        run("rope", x, &|to| {
            (f.rope)(to, w.as_ptr(), w[32..].as_ptr(), 5);
        });
        run("rms", x, &|to| (f.rms)(to, y.as_ptr(), g.as_ptr(), n));
        run("layer_out", x, &|to| {
            (f.layer_out)(to, y.as_ptr(), g.as_ptr(), std::ptr::null(), n);
        });
        run("layer_out with FiLM", x, &|to| {
            (f.layer_out)(to, y.as_ptr(), g.as_ptr(), w.as_ptr(), n);
        });
        run("mel", &[0.; 3 * 64], &|to| {
            (f.mel)(
                inputs.audio.as_ptr(),
                inputs.window.as_ptr(),
                inputs.dft.as_ptr(),
                inputs.bank.as_ptr(),
                0,
                3,
                to,
            );
        });
        for (name, before) in [("conv1", 2), ("conv1 at the start", 0)] {
            run(name, &[0.; 64 * 16], &|to| {
                (f.conv1)(w[2 * 64..].as_ptr(), before, w.as_ptr(), g.as_ptr(), to);
            });
        }
        run("argmax", &[0.], &|to| {
            *to = (f.argmax)(w.as_ptr(), ROW as c_int) as f32;
        });
    }
    out.extend(attention(f, inputs));
    out
}

fn attention(f: &Loops, inputs: &Inputs) -> Results {
    let (q, k) = (&inputs.query, &inputs.key);
    let (mut qp, mut kp) = (vec![1f32; 1024], vec![1f32; 2048]);
    let mut scores = vec![0f32; 32 * 16];
    let mut mixed = vec![0f32; 16 * 64];
    // SAFETY: panels of 16 rows, as giga_loops.h asks for.
    unsafe {
        (f.pack)(
            q.as_ptr(),
            QUERY_STRIDE,
            QUERIES as c_int,
            64,
            qp.as_mut_ptr(),
        );
        (f.pack)(k.as_ptr(), 64, 16, 64, kp.as_mut_ptr());
        (f.pack)(
            k[16 * 64..].as_ptr(),
            64,
            KEYS as c_int - 16,
            64,
            kp[1024..].as_mut_ptr(),
        );
        (f.scores)(qp.as_ptr(), 1, kp.as_ptr(), 2, scores.as_mut_ptr());
    }
    let mut weights = scores.clone();
    // SAFETY: as above.
    unsafe {
        (f.softmax)(weights.as_mut_ptr(), KEYS as c_int, inputs.begin.as_ptr());
        (f.mix)(
            weights.as_ptr(),
            KEYS as c_int,
            inputs.value.as_ptr(),
            VALUE_STRIDE,
            mixed.as_mut_ptr(),
        );
    }
    weights.truncate(KEYS * 16);
    vec![
        ("pack", [qp, kp].concat()),
        ("scores", scores),
        ("softmax", weights),
        ("mix", mixed),
    ]
}

/// The formulas of the loops, one value at a time.
fn plain(inputs: &Inputs) -> Results {
    let Inputs { x, y, g, w, .. } = inputs;
    let n = WIDTH;
    let sigmoid = |v: f32| 1. / (1. + (-f64::from(v)).exp());
    let silu = |v: f64| v / (1. + (-v).exp());
    let swish_r = |v: f64| {
        silu(0.683_202_862_739_563 * v - 0.316_020_011_901_855_47) - 0.012_898_006_476_461_887 * v
            + 0.133_248_575_988_922
    };
    let swish_l = |v: f64| {
        silu(0.639_521_598_815_918 * v - 2.087_040_662_765_503) - 0.021_007_252_857_089_043 * v
            + 0.230_331_644_415_855_4
    };
    let each = |call: &dyn Fn(usize) -> f64| (0..n).map(|i| call(i) as f32).collect::<Vec<_>>();
    let rms = |v: &[f32]| {
        let mean = v.iter().map(|&a| f64::from(a).powi(2)).sum::<f64>() / n as f64;
        1. / (mean + 1e-6).sqrt()
    };
    let near: Vec<f32> = each(&|i| f64::from(y[i]) + (f64::from(x[i]) - f64::from(y[i])) / 4.);
    let layer = |i: usize| f64::from(near[i]) * rms(&near) * f64::from(g[i]);
    let conv1 = |before: usize| -> Vec<f32> {
        (0..64 * 16)
            .map(|at| {
                let (bin, channel) = (at / 16, at % 16);
                let mut sum = f64::from(g[channel]);
                for (t, i) in (2 - before..3).flat_map(|t| (0..3).map(move |i| (t, i))) {
                    if (1..=64).contains(&(bin + i)) {
                        let tap = f64::from(w[(3 * t + i) * 16 + channel]);
                        sum += f64::from(w[t * 64 + bin + i - 1]) * tap;
                    }
                }
                swish_r(sum) as f32
            })
            .collect()
    };
    let largest = (0..ROW).fold(0, |best, i| if w[i] > w[best] { i } else { best });
    let (q, k) = (&inputs.query, &inputs.key);
    // Rows as columns; the missing rows are zero.
    let panel = |rows: &[f32], stride: usize| -> Vec<f32> {
        (0..64 * 16)
            .map(|at| rows.get(at % 16 * stride + at / 16).copied().unwrap_or(0.))
            .collect()
    };
    let scores: Vec<f64> = (0..32 * 16)
        .map(|at| {
            let (key, query) = (at / 16, at % 16);
            let one =
                |i: usize| f64::from(q[query * QUERY_STRIDE + i]) * f64::from(k[key * 64 + i]);
            let there = key < KEYS && query < QUERIES;
            if there { (0..64).map(one).sum() } else { 0. }
        })
        .collect();
    let weights: Vec<f64> = (0..KEYS * 16)
        .map(|at| {
            let (key, query) = (at / 16, at % 16);
            let begin = inputs.begin[query] as usize;
            let sum: f64 = (begin..KEYS).map(|k| scores[k * 16 + query].exp()).sum();
            if key < begin {
                0.
            } else {
                scores[at].exp() / sum
            }
        })
        .collect();
    let mixed: Vec<f64> = (0..16 * 64)
        .map(|at| {
            let (query, i) = (at / 64, at % 64);
            let one = |key: usize| {
                weights[key * 16 + query] * f64::from(inputs.value[key * VALUE_STRIDE + i])
            };
            (0..KEYS).map(one).sum()
        })
        .collect();
    let narrow = |values: &[f64]| values.iter().map(|&v| v as f32).collect::<Vec<_>>();
    vec![
        ("swish_r", each(&|i| swish_r(f64::from(x[i])))),
        ("swish_l", each(&|i| swish_l(f64::from(x[i])))),
        ("gate", each(&|i| f64::from(x[i]) * sigmoid(g[i]))),
        (
            "swish_gate",
            each(&|i| swish_r((f64::from(x[i]) + f64::from(y[i])) * sigmoid(g[i]))),
        ),
        (
            "scale_add",
            each(&|i| f64::from(x[i]) + 0.3 * f64::from(y[i])),
        ),
        (
            "mul_add",
            each(&|i| f64::from(x[i]) + f64::from(y[i]) * f64::from(g[i])),
        ),
        (
            "add_rows",
            each(&|i| f64::from(x[i]) + (0..5).map(|r| f64::from(w[r * n + i])).sum::<f64>()),
        ),
        (
            "rope",
            each(&|i| {
                let (c, s) = (f64::from(w[i % 64 / 2]), f64::from(w[32 + i % 64 / 2]));
                let (a, b) = (f64::from(x[i & !1]), f64::from(x[i | 1]));
                if i % 2 == 0 {
                    a * c - b * s
                } else {
                    a * s + b * c
                }
            }),
        ),
        ("rms", each(&|i| f64::from(y[i]) * rms(y) * f64::from(g[i]))),
        ("layer_out", each(&layer)),
        (
            "layer_out with FiLM",
            each(&|i| layer(i) * (1. + f64::from(w[i])) + f64::from(w[n + i])),
        ),
        ("mel", plain_mel(inputs)),
        ("conv1", conv1(2)),
        ("conv1 at the start", conv1(0)),
        ("argmax", vec![largest as f32]),
        (
            "pack",
            [
                panel(q, QUERY_STRIDE),
                panel(k, 64),
                panel(&k[16 * 64..], 64),
            ]
            .concat(),
        ),
        ("scores", narrow(&scores)),
        ("softmax", narrow(&weights)),
        ("mix", narrow(&mixed)),
    ]
}

fn plain_mel(inputs: &Inputs) -> Vec<f32> {
    let row = |t: usize| {
        let frame: Vec<f64> = (0..320)
            .map(|i| f64::from(inputs.audio[t * 160 + i]) * f64::from(inputs.window[i]))
            .collect();
        let part = |c: usize| -> f64 {
            let taps = inputs.dft[c..].iter().step_by(384);
            frame
                .iter()
                .zip(taps)
                .map(|(&a, &b)| a * f64::from(b))
                .sum()
        };
        let power: Vec<f64> = (0..161)
            .map(|k| part(k).powi(2) + part(192 + k).powi(2))
            .collect();
        (0..64).map(move |b| {
            let taps = inputs.bank[b..].iter().step_by(64);
            let sum: f64 = power
                .iter()
                .zip(taps)
                .map(|(&a, &b)| a * f64::from(b))
                .sum();
            sum.clamp(1e-9, 1e9).ln() as f32
        })
    };
    (0..3).flat_map(row).collect()
}

/// The loops of the "fp16" and "sme2" tables that work in half precision.
const HALF_LOOPS: [&str; 5] = [
    "swish_r",
    "gate",
    "swish_gate",
    "conv1",
    "conv1 at the start",
];

#[test]
fn encoder_loops_follow_their_formulas_in_every_table() {
    let inputs = inputs();
    let plain = plain(&inputs);
    let tables = tables(tstt_giga_loop_tables);
    // These tables work in half precision in some loops. They agree with each other in every bit.
    let half = |table: &Loops| ["fp16", "sme2"].contains(&name(table.name));
    let exact = results(tables[0], &inputs);
    let halves = tables.iter().find(|table| half(table));
    let halves = halves.map(|table| results(table, &inputs));
    for table in tables {
        let start = std::time::Instant::now();
        let got = results(table, &inputs);
        println!("loops {}: {:?}", name(table.name), start.elapsed());
        // The tables of one processor type agree in every bit.
        let coarse = |loop_name| half(table) && HALF_LOOPS.contains(loop_name);
        for (i, (loop_name, a)) in got.iter().enumerate() {
            let same = halves.as_ref().filter(|_| coarse(loop_name));
            let (_, b) = &same.unwrap_or(&exact)[i];
            let bits = |values: &[f32]| values.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
            assert_eq!(bits(a), bits(b), "{}: {loop_name}", name(table.name));
        }
        assert_eq!(got.len(), plain.len());
        for (loop_name, want) in &plain {
            let (_, got) = got.iter().find(|(n, _)| n == loop_name).unwrap();
            assert_eq!(got.len(), want.len(), "{loop_name}");
            let error = if coarse(loop_name) { 3e-3 } else { 1e-5 };
            for (i, (a, b)) in got.iter().zip(want).enumerate() {
                assert!(
                    (a - b).abs() <= error * b.abs().max(1.),
                    "{}: {loop_name} at {i}: {a} is not {b}",
                    name(table.name)
                );
            }
        }
        if let Some(product4) = table.product4 {
            check_product4(product4);
        }
    }
}

fn check_product4(product4: unsafe extern "C" fn(*const f32, *const f32, c_int, *mut f32)) {
    let mut random = Random(5);
    let k = 144;
    let (x, w) = (random.floats(16 * k, 1.), random.floats(16 * k, 1.));
    let mut sums = vec![0f32; 4 * 256];
    // SAFETY: 16 packed rows, 16 packed columns and four blocks of 16 x 16 sums.
    unsafe { product4(x.as_ptr(), w.as_ptr(), k as c_int, sums.as_mut_ptr()) };
    for lane in 0..4 {
        for r in 0..16 {
            for c in 0..16 {
                let want = (lane..k)
                    .step_by(4)
                    .fold(0f32, |sum, i| x[16 * i + r].mul_add(w[16 * i + c], sum));
                let got = sums[lane * 256 + 16 * r + c];
                assert_eq!(got.to_bits(), want.to_bits(), "lane {lane}, {r}, {c}");
            }
        }
    }
}

/// A tensor file: name, type, shape, data and row scales.
#[derive(Default)]
struct Tensors {
    entries: Vec<[u8; 128]>,
    data: Vec<u8>,
}

impl Tensors {
    const FLOAT: u32 = 0;
    const INT8: u32 = 1;
    const BYTES: u32 = 3;

    fn blob(&mut self, bytes: impl IntoIterator<Item = u8>) -> (u64, u64) {
        self.data.resize(self.data.len().next_multiple_of(64), 0);
        let start = self.data.len();
        self.data.extend(bytes);
        (start as u64, (self.data.len() - start) as u64)
    }

    fn add(&mut self, name: &str, kind: u32, shape: &[usize], bytes: Vec<u8>, scales: &[f32]) {
        let mut entry = [0u8; 128];
        entry[..name.len()].copy_from_slice(name.as_bytes());
        let group = if kind == Self::INT8 { shape[1] } else { 0 };
        let dim = |i: usize| shape.get(i).copied().unwrap_or(1) as u32;
        let words = [
            kind,
            shape.len() as u32,
            dim(0),
            dim(1),
            1,
            1,
            group as u32,
            0,
        ];
        for (to, word) in entry[64..96].chunks_mut(4).zip(words) {
            to.copy_from_slice(&word.to_le_bytes());
        }
        let (at, len) = self.blob(bytes);
        let (scale_at, scale_len) = self.blob(scales.iter().flat_map(|s| s.to_le_bytes()));
        for (to, word) in entry[96..]
            .chunks_mut(8)
            .zip([at, len, scale_at, scale_len])
        {
            to.copy_from_slice(&word.to_le_bytes());
        }
        self.entries.push(entry);
    }

    fn floats(&mut self, name: &str, shape: &[usize], values: &[f32]) {
        assert_eq!(values.len(), shape.iter().product::<usize>());
        let bytes = values.iter().flat_map(|v| v.to_le_bytes()).collect();
        self.add(name, Self::FLOAT, shape, bytes, &[]);
    }

    /// Per-row int8 weights that keep the size of their input.
    fn matrix(&mut self, name: &str, rows: usize, k: usize, random: &mut Random) {
        let bytes = (0..rows * k).map(|_| random.byte() as u8).collect();
        let scale = 1.7 / 127. / (k as f32).sqrt();
        let scales: Vec<f32> = (0..rows)
            .map(|r| scale * (0.7 + 0.1 * (r % 7) as f32))
            .collect();
        self.add(name, Self::INT8, &[rows, k], bytes, &scales);
    }

    fn linear(&mut self, name: &str, rows: usize, k: usize, random: &mut Random) {
        self.matrix(&format!("{name}.w"), rows, k, random);
        self.floats(&format!("{name}.b"), &[rows], &random.floats(rows, 0.1));
    }

    fn file(self) -> Vec<u8> {
        let base = (76 + 128 * self.entries.len()).next_multiple_of(64);
        let mut file = b"TSTT".to_vec();
        for word in [4, self.entries.len() as u32].into_iter().chain([0; 16]) {
            file.extend(word.to_le_bytes());
        }
        for mut entry in self.entries {
            for field in [96, 112] {
                let at = u64::from_le_bytes(entry[field..field + 8].try_into().unwrap());
                entry[field..field + 8].copy_from_slice(&(at + base as u64).to_le_bytes());
            }
            file.extend(entry);
        }
        file.resize(base, 0);
        file.extend(self.data);
        file
    }
}

/// A GigaAM model with the fixed front end, one or two small layers in each stack, and random weights. All its pieces
/// are about as likely, or it is `sure` that it hears the first one.
fn tiny_giga(sure: bool) -> Vec<u8> {
    const DIMS: [usize; 3] = [1024, 320, 256];
    const LAYERS: [usize; 3] = [1, 2, 1];
    const HEADS: [usize; 3] = [4, 5, 4];
    const STEPS: [usize; 3] = [1, 2, 1];
    const KERNELS: [usize; 3] = [5, 3, 5];
    const WIDEN: [usize; 3] = [1, 4, 2];
    let (emb, hidden, joint, pieces, fusion) = (16, 32, 32, 40, 64);
    let mut r = Random(1234);
    let mut t = Tensors::default();
    let window: Vec<f32> = (0..320).map(|i| (i as f32 / 101.).sin().abs()).collect();
    t.floats("fe.window", &[320], &window);
    let bank: Vec<f32> = (0..64 * 161)
        .map(|i| f32::from(u8::from((i % 161) / 2 == i / 161)))
        .collect();
    t.floats("fe.fb", &[64, 161], &bank);
    t.floats("fe.c1.w", &[16, 9], &r.floats(16 * 9, 0.2));
    t.floats("fe.c1.b", &[16], &r.floats(16, 0.2));
    t.floats("fe.c2.w", &[64, 144], &r.floats(64 * 144, 0.14));
    t.floats("fe.c2.b", &[64], &r.floats(64, 0.2));
    t.floats("fe.c3.w", &[128, 576], &r.floats(128 * 576, 0.07));
    t.floats("fe.c3.b", &[128], &r.floats(128, 0.2));
    t.floats("fe.cn.dw.w", &[128, 9], &r.floats(128 * 9, 0.3));
    t.floats("fe.cn.dw.b", &[128], &r.floats(128, 0.2));
    t.linear("fe.cn.pw1", 384, 128, &mut r);
    t.linear("fe.cn.pw2", 128, 384, &mut r);
    t.linear("fe.out", 1024, 1920, &mut r);
    let mut layer = 0;
    for s in 0..3 {
        let (d, heads, input) = (DIMS[s], 64 * HEADS[s], 1024 * STEPS[s]);
        t.matrix(&format!("s{s}.proj.w"), d, input, &mut r);
        t.matrix(&format!("s{s}.projT.w"), input, d, &mut r);
        t.floats(
            &format!("s{s}.rs"),
            &[LAYERS[s] + 1],
            &r.floats(LAYERS[s] + 1, 0.9),
        );
        t.floats(&format!("s{s}.is"), &[1], &[0.9]);
        for j in 0..LAYERS[s] {
            let p = format!("l{layer}");
            for part in [1, 2] {
                t.linear(&format!("{p}.{part}.in"), WIDEN[s] * d, d, &mut r);
                t.linear(&format!("{p}.{part}.out"), d, WIDEN[s] * d, &mut r);
            }
            t.linear(&format!("{p}.qk"), 2 * heads, d, &mut r);
            t.linear(&format!("{p}.vg"), 3 * heads, d, &mut r);
            t.linear(&format!("{p}.ao"), d, heads, &mut r);
            t.linear(&format!("{p}.ci"), 2 * d, d, &mut r);
            t.linear(&format!("{p}.co"), d, d, &mut r);
            t.floats(&format!("{p}.qkn"), &[d], &vec![1.5; d]);
            let taps = [KERNELS[s], d];
            t.floats(&format!("{p}.cdw.w"), &taps, &r.floats(taps[0] * d, 0.5));
            for name in ["cdw.b", "cwm"] {
                t.floats(&format!("{p}.{name}"), &[d], &r.floats(d, 0.2));
            }
            t.floats(&format!("{p}.norm"), &[d], &vec![1.1; d]);
            if j == 0 {
                t.floats(
                    &format!("{p}.film.w"),
                    &[2 * d, emb],
                    &r.floats(2 * d * emb, 0.1),
                );
                t.floats(&format!("{p}.film.b"), &[2 * d], &r.floats(2 * d, 0.1));
            }
            layer += 1;
        }
    }
    t.floats("lang", &[3, emb], &r.floats(3 * emb, 1.));
    let angle = |i: usize| (i / 32) as f32 * 0.5f32.powi((i % 32) as i32 / 3);
    let turn = |f: fn(f32) -> f32| (0..10_000 * 32).map(|i| f(angle(i))).collect::<Vec<_>>();
    t.floats("rope.cos", &[10_000, 32], &turn(f32::cos));
    t.floats("rope.sin", &[10_000, 32], &turn(f32::sin));
    t.linear("lf.w1", fusion, 1024, &mut r);
    t.floats("lf.w1l", &[fusion, emb], &r.floats(fusion * emb, 0.2));
    t.linear("lf.w2", 1024, fusion, &mut r);
    for head in ["raw", "e2e"] {
        let gates = 4 * hidden;
        let start = [pieces + 2, gates];
        t.floats(
            &format!("{head}.gx"),
            &start,
            &r.floats(start[0] * gates, 1.),
        );
        t.floats(
            &format!("{head}.whh"),
            &[gates, hidden],
            &r.floats(gates * hidden, 0.3),
        );
        t.linear(&format!("{head}.enc"), joint, 1024, &mut r);
        t.linear(&format!("{head}.pred"), joint, hidden, &mut r);
        t.matrix(&format!("{head}.out.w"), pieces + 1, joint, &mut r);
        let mut bias = r.floats(pieces + 1, 0.1);
        bias[pieces] = 0.6; // blank
        if sure {
            bias[0] = 3.;
            bias[1..pieces].fill(-6.);
            bias[12] = 0.;
            bias[15] = 0.;
        }
        t.floats(&format!("{head}.out.b"), &[pieces + 1], &bias);
        let letter = |i: usize| char::from(b'a' + (i % 26) as u8);
        let vocab: String = (0..pieces)
            .map(|i| match i {
                // `words.c` has one of them for English only and the other one for the rest.
                12 => "\u{2581}cash\0".to_owned(),
                15 => "\u{2581}checkout\0".to_owned(),
                _ => format!(
                    "{}{}{}\0",
                    if i % 3 == 0 { "\u{2581}" } else { "" },
                    letter(i),
                    letter(i / 26)
                ),
            })
            .collect();
        t.add(
            &format!("{head}.vocab"),
            Tensors::BYTES,
            &[vocab.len()],
            vocab.into(),
            &[],
        );
    }
    let word = |v: usize| (v as u32).to_le_bytes();
    let mut cfg: Vec<u8> = [1, 64, 3]
        .into_iter()
        .chain(STEPS)
        .chain(DIMS)
        .chain(LAYERS)
        .chain(HEADS)
        .chain([64; 6])
        .chain(WIDEN)
        .chain(KERNELS)
        .chain([emb, 2, hidden, joint, pieces, pieces, 3, fusion])
        .flat_map(word)
        .collect();
    cfg.extend([1f32, 1e-3].iter().flat_map(|v| v.to_le_bytes()));
    cfg.extend(b"pl\0\0en\0\0");
    t.add("giga.cfg", Tensors::BYTES, &[cfg.len()], cfg, &[]);
    t.file()
}

fn open(path: &Path, flags: c_int) -> Model {
    let c = CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: c is a NUL-terminated path.
    let raw = NonNull::new(unsafe { tstt_load_ex(c.as_ptr(), flags) }).unwrap();
    Model(Arc::new(Shared {
        handle: Mutex::new(Handle(raw)),
        raw,
    }))
}

#[derive(Debug, PartialEq)]
struct Heard {
    full: Reading,
    live: (String, Vec<String>),
}

fn hear(model: &Model, audio: &[f32], threads: usize, language: Option<&str>) -> Heard {
    let mut stream = model.stream_in(language, 640, threads).unwrap();
    for part in audio.chunks(5_000) {
        stream.feed(part).unwrap();
    }
    stream.finish().unwrap();
    Heard {
        full: read(&mut model.reader(threads).unwrap(), language, audio),
        live: (
            stream.text().to_owned(),
            stream.tokens().iter().map(|t| format!("{t:?}")).collect(),
        ),
    }
}

fn read(reader: &mut Reader, language: Option<&str>, audio: &[f32]) -> Reading {
    reader.read(language, audio, false).unwrap().0
}

/// The small model, opened once for each set of flags. Its file is gone afterwards.
fn open_tiny<const N: usize>(name: &str, flags: [c_int; N]) -> [Model; N] {
    let file = format!("vis-tiny-giga-{name}-{}.tstt", std::process::id());
    let path = std::env::temp_dir().join(file);
    std::fs::write(&path, tiny_giga(name == "sure")).unwrap();
    let models = flags.map(|flags| open(&path, flags));
    // Windows keeps a file that is mapped.
    drop(std::fs::remove_file(&path));
    models
}

/// A tone that changes its pitch and its loudness, with noise.
fn voice(samples: usize) -> Vec<f32> {
    let mut random = Random(17);
    (0..samples)
        .map(|i| {
            let t = i as f32 / SECOND as f32;
            let voice = (t * 900. * (1. + (t * 3.).sin() / 9.)).sin() * (t * 11.).sin().abs();
            voice * 0.4 + random.float(0.02)
        })
        .collect()
}

#[test]
fn a_recording_longer_than_the_position_table_is_split() {
    let [model] = open_tiny("long", [0]);
    model.set_threads(4).unwrap();
    // The model file has positions for 400 seconds.
    let audio = voice(401 * SECOND);
    let split = model.transcribe(&audio, Some(20.)).unwrap();
    assert!(!split.is_empty());
    assert_eq!(model.transcribe(&audio, None).unwrap(), split);
    let mut reader = model.reader(4).unwrap();
    assert!(reader.read(None, &audio, false).is_err());
}

#[test]
fn a_small_giga_model_reads_the_same_on_every_path() {
    const BASELINE_KERNELS: c_int = 4;
    const NO_PANELS: c_int = 2048;
    let audio = voice(6 * SECOND + 777);
    let [fast, rows, plain] = open_tiny("paths", [0, NO_PANELS, BASELINE_KERNELS]);
    let panels = tables(tstt_panel_tables);
    let panels: Vec<&str> = panels.iter().map(|table| name(table.name)).collect();
    println!("panels of this CPU: {panels:?}");
    for (path, model) in [("fast", &fast), ("no panels", &rows), ("plain", &plain)] {
        let start = std::time::Instant::now();
        hear(model, &audio, 1, None);
        println!("{path}: {:?}, {}", start.elapsed(), model.info());
    }
    for language in [None, Some("pl")] {
        let heard = hear(&fast, &audio, 4, language);
        assert!(heard.full.tokens.len() > 20, "{heard:?}");
        assert!(heard.live.1.len() > 20, "{heard:?}");
        // The threads never change a result.
        assert_eq!(heard, hear(&fast, &audio, 1, language));
        // The packed products are the same sums.
        assert_eq!(heard, hear(&rows, &audio, 3, language));
        // The plain path rounds in other places, so it agrees only with itself.
        let heard = hear(&plain, &audio, 2, language);
        assert_eq!(heard, hear(&plain, &audio, 1, language));
    }
    assert_ne!(
        hear(&fast, &audio, 4, None).full.text,
        hear(&fast, &audio, 4, Some("en")).full.text,
        "the language conditioning follows the language"
    );
}

/// Packed weights split a product by rows and columns, in more tasks with more threads.
#[cfg(unix)]
#[test]
fn packed_weights_read_the_same_with_any_thread_count() {
    let audio = voice(9 * SECOND + 431);
    let file = format!("vis-tiny-giga-rows-{}.tstt", std::process::id());
    let path = std::env::temp_dir().join(file);
    let side = path.with_extension("panels");
    std::fs::write(&path, tiny_giga(false)).unwrap();
    let plain = Model::open(&path).unwrap();
    if plain.wants_panels() {
        assert!(plain.write_panels(&side));
        let packed = Model::open_with(&path, Some(&side)).unwrap();
        assert!(!packed.wants_panels());
        let one = hear(&plain, &audio, 1, Some("pl"));
        for threads in [1, 2, 3, 8, 16] {
            assert_eq!(one, hear(&packed, &audio, threads, Some("pl")), "{threads}");
        }
    }
    drop(std::fs::remove_file(&path));
    drop(std::fs::remove_file(&side));
}

/// The last chunk of a stream holds only the frames that are there, whatever their number.
#[test]
fn a_stream_of_any_length_reads_the_same_on_every_path() {
    const NO_PANELS: c_int = 2048;
    let audio = voice(3 * SECOND);
    let [fast, rows] = open_tiny("ends", [0, NO_PANELS]);
    for frames in (1..=64).step_by(3) {
        let part = &audio[..(128 + frames) * 160 + 160];
        let heard = hear(&fast, part, 2, Some("pl"));
        assert_eq!(heard, hear(&fast, part, 1, Some("pl")), "{frames}");
        assert_eq!(heard, hear(&rows, part, 3, Some("pl")), "{frames}");
    }
}

/// One job of the thread pool: how often each task ran, and whether a thread number was too high.
struct Job {
    threads: usize,
    runs: Vec<AtomicU32>,
    strangers: AtomicU32,
}

unsafe extern "C" fn count_run(job: *mut c_void, task: c_int, thread: c_int) {
    // SAFETY: the job lives until tstt_pool_run returns, and all its fields are shared.
    let job = unsafe { &*job.cast::<Job>() };
    job.runs[task as usize].fetch_add(1, Ordering::Relaxed);
    if thread as usize >= job.threads {
        job.strangers.fetch_add(1, Ordering::Relaxed);
    }
}

#[test]
fn the_thread_pool_runs_each_task_of_each_job_once() {
    let mut random = Random(77);
    for threads in [2, 5, 11] {
        // SAFETY: the pool is freed below, after its last job.
        let pool = unsafe { tstt_pool_new(threads as c_int) };
        for round in 0..5_000 {
            let tasks = 1 + random.next() as usize % 40;
            // The job is freed after each round, so a late worker that still uses it is found.
            let mut job = Box::new(Job {
                threads,
                runs: (0..tasks).map(|_| AtomicU32::new(0)).collect(),
                strangers: AtomicU32::new(0),
            });
            // SAFETY: the job is alive during the call.
            unsafe { tstt_pool_run(pool, tasks as c_int, count_run, (&raw mut *job).cast()) };
            assert!(
                job.runs
                    .iter()
                    .all(|runs| runs.load(Ordering::Relaxed) == 1)
            );
            assert_eq!(job.strangers.load(Ordering::Relaxed), 0);
            if round % 100 == 0 {
                // The workers fall asleep, and the next job wakes them.
                std::thread::sleep(std::time::Duration::from_micros(300));
            }
        }
        // SAFETY: no job runs.
        unsafe { tstt_pool_free(pool) };
    }
}

/// `tstt_match` in `c/src/internal.h`.
#[repr(C)]
#[derive(Default)]
struct Match {
    node: c_int,
    inside: c_int,
    tail: c_int,
    word: f32,
    part: f32,
}

/// `tstt_words` in `c/src/internal.h`.
#[repr(C)]
struct RawWords {
    _private: [u8; 0],
}

/// A list of its own for one test, in place of the software words.
struct Words(NonNull<RawWords>);

// SAFETY: a list never changes, and readings only look at it.
unsafe impl Sync for Words {}

impl Words {
    fn new(model: Option<&Model>, words: &[&str], bonus: f32, beam: c_int) -> Option<Self> {
        let list = CString::new(words.join("\n")).unwrap();
        // SAFETY: the engine copies the NUL-terminated list. The model outlives this test.
        NonNull::new(unsafe {
            match model {
                Some(model) => tstt_model_words(model.0.raw.as_ptr(), list.as_ptr(), bonus, beam),
                None => tstt_words_new(list.as_ptr(), bonus, beam, std::ptr::null(), 0),
            }
        })
        .map(Self)
    }
}

impl Drop for Words {
    fn drop(&mut self) {
        // SAFETY: the engine made it, and no reading uses it any more.
        unsafe { tstt_words_free(self.0.as_ptr()) }
    }
}

unsafe extern "C" {
    fn tstt_words_new(
        list: *const c_char,
        bonus: f32,
        beam: c_int,
        vocab: *const *const c_char,
        tokens: c_int,
    ) -> *mut RawWords;
    fn tstt_words_free(words: *mut RawWords);
    fn tstt_software_words(
        english: c_int,
        vocab: *const *const c_char,
        tokens: c_int,
    ) -> *mut RawWords;
    fn tstt_model_words(
        model: *const RawModel,
        list: *const c_char,
        bonus: f32,
        beam: c_int,
    ) -> *mut RawWords;
    fn tstt_words_step(words: *const RawWords, at: *mut Match, piece: *const c_char) -> f32;
    fn tstt_state_set_mode(state: *mut RawState, mode: *const c_char) -> c_int;
    fn tstt_state_set_words(
        state: *mut RawState,
        english: *const RawWords,
        others: *const RawWords,
    ) -> c_int;
}

/// What a list adds to a text of these tokens. A word that the text does not finish adds nothing.
fn earned(words: &Words, tokens: &[&str]) -> f32 {
    let mut at = Match::default();
    let mut sum = 0.;
    for token in tokens {
        let piece = CString::new(token.replace('_', "\u{2581}")).unwrap();
        // SAFETY: the list, the place and the NUL-terminated piece are alive during the call.
        sum += unsafe { tstt_words_step(words.0.as_ptr(), &raw mut at, piece.as_ptr()) };
    }
    sum - at.part
}

#[test]
fn each_letter_of_a_listed_word_earns_the_bonus() {
    let list = [
        "commit",
        "pull request",
        "Release",
        "release notes",
        "Vis",
        "deploy",
        "deployment",
    ];
    let words = Words::new(None, &list, 1., 4).unwrap();
    for (tokens, bonus) in [
        (&["_com", "mit"][..], 6.),
        (&["_", "Com", "MIT", "."], 6.),
        (&["_co", "_mit"], 0.),
        (&["_com"], 0.),
        // The word has to start where the list has its first letter.
        (&["_re", "com", "mit"], 0.),
        (&["_pre", "-", "com", "mit"], 6.),
        // An ending of three letters stays, whatever its bytes are. A longer one makes another word.
        (&["_com", "mit", "ami", "_i"], 6.),
        (&["_com", "mit", "\u{17c}\u{f3}\u{142}"], 6.),
        (&["_com", "mit", "ment"], 0.),
        (&["_Vis", "ta", "_com", "mit"], 9.),
        // A phrase, and what is left of it when it breaks off.
        (&["_pull", "_re", "quest"], 12.),
        (&["_pull", "_com", "mit"], 6.),
        (&["_release", "_no"], 7.),
        (&["_release", "_now", "_com", "mit"], 13.),
        (&["_release", "_no", "tes"], 13.),
        // A longer listed word keeps the bonus of the shorter one, and so does the start of the longer one.
        (&["_deploy", "ment"], 10.),
        (&["_deploy", "men"], 6.),
        (&["_deploy", "mental"], 10.),
    ] {
        assert_eq!(earned(&words, tokens), bonus, "{tokens:?}");
    }
}

#[test]
fn a_word_list_has_limits() {
    let long = "a".repeat(65_536);
    assert!(Words::new(None, &[&long], 1., 4).is_some());
    assert!(Words::new(None, &[], 1., 4).is_some());
    for (words, bonus, beam) in [
        (&[&long, "b"][..], 1., 4),
        (&["a"], -1., 4),
        (&["a"], f32::NAN, 4),
        (&["a"], 9., 4),
        (&["a"], 1., 0),
        (&["a"], 1., 9),
    ] {
        assert!(Words::new(None, words, bonus, beam).is_none());
    }
}

/// The lists are string literals in `words.c`, so the compiler does not see a missing line break or a word twice.
#[test]
fn the_software_lists_hold_each_word_once() {
    let source = include_str!("../c/src/words.c");
    let list = |name: &str| -> Vec<&str> {
        let (_, rest) = source.split_once(&format!("#define {name} ")).unwrap();
        // The last line of a macro has no backslash.
        let last = rest.lines().position(|line| !line.ends_with('\\')).unwrap();
        let quoted = rest
            .lines()
            .take(last + 1)
            .filter_map(|line| line.split('"').nth(1));
        quoted
            .flat_map(|line| line.split_terminator("\\n"))
            .collect()
    };
    let shared = [list("SOFTWARE"), list("ORDINARY")].concat();
    let others = [list("NOT_IN_ENGLISH"), list("ORDINARY_OTHERS")].concat();
    for (english, own, bonus) in [(1, list("ORDINARY_ENGLISH"), 1.), (0, others, 1.5)] {
        // SAFETY: a list without a vocabulary reads no other memory.
        let words = unsafe { tstt_software_words(english, std::ptr::null(), 0) };
        let words = Words(NonNull::new(words).unwrap());
        let mut seen = std::collections::HashSet::new();
        for word in shared.iter().copied().chain(own) {
            let letters = |c: char| c.is_alphanumeric() || c == ' ' || c == '-';
            assert!(word.chars().all(letters), "{word}");
            assert!(seen.insert(word.to_lowercase()), "{word}");
            let length = f32::from(u8::try_from(word.chars().count()).unwrap());
            let token = format!("_{}", word.replace(' ', "_"));
            assert_eq!(earned(&words, &[&token]), length * bonus, "{word}");
        }
        assert!(seen.len() > 150, "{}", seen.len());
    }
}

fn prefer(reader: &mut Reader, audio: &[f32], words: &Words) -> Reading {
    let (state, words) = (reader.raw.as_ptr(), words.0.as_ptr());
    // SAFETY: a valid state with one owner, and the list outlives the reading.
    assert_eq!(unsafe { tstt_state_set_words(state, words, words) }, 0);
    reader.decode(audio).unwrap().0
}

#[test]
fn a_word_list_changes_only_the_reading_that_asks_for_it() {
    let audio = voice(3 * SECOND);
    let [model] = open_tiny("words", [0]);
    let mut reader = model.reader(2).unwrap();
    let plain = read(&mut reader, None, &audio);
    assert!(plain.tokens.len() > 8, "{plain:?}");

    // Nobody can say this word: the vocabulary has no digits.
    let strange = Words::new(Some(&model), &["42"], 1.5, 6).unwrap();
    assert_eq!(prefer(&mut reader, &audio, &strange), plain);

    // Random weights say nothing, so only a strong bonus moves them.
    let words = Words::new(Some(&model), &["gahaia"], 4., 4).unwrap();
    let heard = prefer(&mut reader, &audio, &words);
    assert!(!plain.text.contains("gahaia"), "{plain:?}");
    assert!(heard.text.contains("gahaia"), "{heard:?}");
    tests::check_emissions(&heard.text, &heard.tokens, audio.len());
    let confidences: Vec<f32> = plain.tokens.iter().map(|token| token.confidence).collect();
    assert_eq!(heard.plain, confidences);

    assert_eq!(read(&mut reader, None, &audio), plain);
    assert_eq!(model.transcribe(&audio, None).unwrap(), plain.text);
}

/// A strong bonus must not make the engine stay silent where it heard speech: "Zrób commiti." for "Zrób commit i push
/// na main."
#[test]
fn a_preferred_word_never_costs_the_rest_of_the_speech() {
    /// The same token can move by three rows of 40 ms between two readings.
    const SHIFT: i64 = 120;
    let times = |reading: &Reading| -> Vec<i64> {
        let times = reading.tokens.iter().map(|token| token.time_ms);
        times.map(|time| i64::try_from(time).unwrap()).collect()
    };
    let audio = voice(6 * SECOND);
    let [model] = open_tiny("covers", [0]);
    let mut reader = model.reader(4).unwrap();
    let lists =
        ["gahaia", "baca", "ga"].map(|word| Words::new(Some(&model), &[word], 8., 8).unwrap());
    let mut changed = 0;
    for part in audio.windows(2 * SECOND).step_by(SECOND / 4) {
        let plain = read(&mut reader, None, part);
        for words in &lists {
            let heard = prefer(&mut reader, part, words);
            changed += usize::from(heard.text != plain.text);
            let twice = |reading: &Reading| {
                let mut pairs = reading.tokens.array_windows();
                pairs.any(|[a, b]| (a.id, a.time_ms) == (b.id, b.time_ms))
            };
            assert!(twice(&plain) || !twice(&heard), "{plain:?} {heard:?}");
            let kept = times(&heard);
            let starts = std::iter::once(-SHIFT - 1).chain(kept.iter().copied());
            let ends = kept.iter().copied().chain([i64::MAX]);
            for (start, end) in starts.zip(ends) {
                let gap = start + SHIFT + 1..end - SHIFT;
                let lost = times(&plain)
                    .iter()
                    .filter(|time| gap.contains(time))
                    .count();
                assert!(lost <= 3, "{lost} tokens lost: {plain:?} {heard:?}");
            }
        }
    }
    assert!(changed > 0);
}

/// Developers say "checkout" in every language, but English says "check out" too.
#[test]
fn the_software_words_follow_the_language_and_one_call() {
    let audio = voice(6 * SECOND);
    // Noise makes a reading as weak as this one. A listed word would only be a guess there.
    let [weak] = open_tiny("weak", [0]);
    let mut reader = weak.reader(1).unwrap();
    for language in [Some("pl"), Some("en")] {
        let [plain, heard] = [false, true].map(|on| reader.read(language, &audio, on).unwrap().0);
        assert_eq!(heard, plain);
    }
    let [model] = open_tiny("sure", [0]);
    let mut reader = model.reader(4).unwrap();
    let state = reader.raw.as_ptr();
    for (language, word, other) in [
        (Some("pl"), "checkout", "cash"),
        (Some("en"), "cash", "checkout"),
        (None, "cash", "checkout"),
    ] {
        let mut read = |software| reader.read(language, &audio, software).unwrap().0;
        let count = |reading: &Reading, word| reading.text.matches(word).count();
        let (plain, heard) = (read(false), read(true));
        assert!(
            count(&heard, word) > count(&plain, word),
            "{plain:?} {heard:?}"
        );
        assert!(
            count(&heard, other) <= count(&plain, other),
            "{plain:?} {heard:?}"
        );
        // The next reading did not ask for them, and a verbatim one never gets them.
        assert_eq!(read(false), plain);
        // SAFETY: a valid state with one owner; the engine reads the mode during the call.
        let mode = |mode: &CStr| unsafe { tstt_state_set_mode(state, mode.as_ptr()) };
        assert_eq!(mode(c"verbatim"), 0);
        assert_eq!(read(true), read(false));
        assert_eq!(mode(c"clean"), 0);
    }
}

/// The search runs here, but it finds nothing better.
#[test]
fn a_search_without_a_find_changes_nothing() {
    let audio = voice(2 * SECOND);
    let [model] = open_tiny("one", [0]);
    let mut reader = model.reader(2).unwrap();
    let one = Words::new(Some(&model), &["gahaia"], 1e-3, 1).unwrap();
    for part in audio.windows(SECOND).step_by(SECOND / 10) {
        let plain = read(&mut reader, Some("pl"), part);
        let heard = prefer(&mut reader, part, &one);
        assert_eq!((heard.text, heard.tokens), (plain.text, plain.tokens));
    }
}

#[test]
fn readers_beside_each_other_keep_their_own_language_and_words() {
    let audio = voice(2 * SECOND);
    let [model] = open_tiny("shared", [0]);
    let words = Words::new(Some(&model), &["gahaia", "baca"], 4., 6).unwrap();
    let alone = |threads, language, list: Option<&Words>| {
        let mut reader = model.reader(threads).unwrap();
        let plain = read(&mut reader, language, &audio);
        list.map_or(plain, |words| prefer(&mut reader, &audio, words))
    };
    let kinds = [
        (Some("pl"), None),
        (Some("en"), None),
        (Some("pl"), Some(&words)),
    ];
    let want = kinds.map(|(language, list)| alone(1, language, list));
    assert!(want[2].text.contains("gahaia"), "{want:?}");
    assert_ne!(want[0], want[1]);
    std::thread::scope(|scope| {
        for threads in 1..=3 {
            for ((language, list), want) in kinds.iter().zip(&want) {
                let alone = &alone;
                scope.spawn(move || {
                    for _ in 0..3 {
                        assert_eq!(alone(threads, *language, *list), *want);
                    }
                });
            }
        }
    });
}

/// The beam has one block of memory for the whole window. The sanitizers watch its ends.
#[test]
fn the_widest_beam_reads_a_long_window() {
    let audio = voice(20 * SECOND);
    let [model] = open_tiny("wide", [0]);
    let words = Words::new(Some(&model), &["gahaia", "ba", "ca", "da"], 8., 8).unwrap();
    let heard = prefer(&mut model.reader(4).unwrap(), &audio, &words);
    assert!(heard.tokens.len() > 250, "{}", heard.tokens.len());
    tests::check_emissions(&heard.text, &heard.tokens, audio.len());
}
