//! Measure the selected encoder on the same JSON sample with either feature set.
use std::{env, fs, hint::black_box, time::Instant};
use vis_codec::compression::{compress, decompress};

fn sample() -> String {
    const SIZE: usize = 1_048_576;
    let mut json = String::with_capacity(SIZE);
    json.push_str("{\"rows\":[");
    let words = ["queued", "running", "finished", "cancelled"];
    for i in 0u32.. {
        let id = i.wrapping_mul(2_654_435_761);
        let row = format!(
            "{{\"id\":\"{id:08x}\",\"status\":\"{}\",\"ms\":{},\"message\":\"session turn event\"}},",
            words[i as usize % 4],
            (id >> 21) % 1000
        );
        if json.len() + row.len() + 10 > SIZE {
            break;
        }
        json.push_str(&row);
    }
    json.pop();
    json.push_str("],\"pad\":\"");
    json.extend(std::iter::repeat_n('x', SIZE - 2 - json.len()));
    json.push_str("\"}");
    assert_eq!(json.len(), SIZE);
    json
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let sample = sample();
    let data = sample.as_bytes();
    let frame = compress(data)?;
    assert_eq!(decompress(&frame, data.len())?, data);
    for _ in 0..3 {
        black_box(compress(black_box(data))?);
        black_box(decompress(black_box(&frame), data.len())?);
    }
    const RUNS: f64 = 20.0;
    let start = Instant::now();
    for _ in 0..RUNS as usize {
        black_box(compress(black_box(data))?);
    }
    let encode_ms = start.elapsed().as_secs_f64() * 1000.0 / RUNS;
    let start = Instant::now();
    for _ in 0..RUNS as usize {
        black_box(decompress(black_box(&frame), data.len())?);
    }
    let decode_ms = start.elapsed().as_secs_f64() * 1000.0 / RUNS;
    let percent = 100.0 * frame.len() as f64 / data.len() as f64;
    println!(
        "{} -> {} bytes ({percent:.2}%); encode {encode_ms:.3} ms; decode {decode_ms:.3} ms",
        data.len(),
        frame.len()
    );
    if let Some(prefix) = env::args().nth(1) {
        fs::write(format!("{prefix}.json"), data)?;
        fs::write(format!("{prefix}.zst"), frame)?;
    }
    Ok(())
}
