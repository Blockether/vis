use serde_json::{Value, json};

struct Word {
    text: String,
    start: f64,
    end: f64,
}

fn words(result: &Value, offset: f64) -> Vec<Word> {
    let mut words = Vec::<Word>::new();
    let (Some(tokens), Some(starts)) =
        (result["tokens"].as_array(), result["timestamps"].as_array())
    else {
        return words;
    };
    for (i, (piece, start)) in tokens.iter().zip(starts).enumerate() {
        let (Some(piece), Some(start)) = (piece.as_str(), start.as_f64()) else {
            continue;
        };
        let start = start + offset;
        let end = start + result["durations"][i].as_f64().unwrap_or_default().max(0.0);
        let text = piece.replace('▁', "");
        if !piece.starts_with('▁')
            && let Some(previous) = words.last_mut()
        {
            previous.text.push_str(&text);
            previous.end = previous.end.max(end);
        } else {
            words.push(Word { text, start, end });
        }
    }
    words.retain(|word| !word.text.trim().is_empty());
    for i in 0..words.len() {
        if words[i].end <= words[i].start {
            words[i].end = words
                .get(i + 1)
                .map_or(words[i].start + 0.2, |word| word.start);
        }
    }
    words
}

fn outer(text: &str) -> &str {
    text.trim_matches(|c: char| !c.is_alphanumeric() && !c.is_whitespace())
}

fn comparable(word: &Word) -> String {
    outer(&word.text).to_lowercase()
}

fn clean(words: Vec<Word>) -> Vec<Word> {
    let mut input = words.into_iter().peekable();
    let mut words = Vec::new();
    while let Some(word) = input.next() {
        let key = comparable(&word);
        let paired = match key.as_str() {
            "you" => Some("know"),
            "i" => Some("mean"),
            _ => None,
        };
        if let Some(pair) = paired
            && input.peek().is_some_and(|next| comparable(next) == pair)
        {
            input.next();
        } else if !word.text.trim().is_empty()
            && !matches!(
                key.as_str(),
                "ah" | "eh" | "er" | "erm" | "hm" | "hmm" | "mm" | "uh" | "um" | "huh"
            )
        {
            words.push(word);
        }
    }
    let mut i = 0;
    while i < words.len() {
        let limit = ((words.len() - i) / 2).min(4);
        let repeat = (1..=limit).rev().find(|&n| {
            words[i..i + n]
                .iter()
                .map(comparable)
                .eq(words[i + n..i + n * 2].iter().map(comparable))
        });
        if let Some(n) = repeat {
            words.drain(i + n..i + n * 2);
            for word in &mut words[..i + n] {
                let stripped = outer(&word.text);
                if !stripped.trim().is_empty() && stripped.len() != word.text.len() {
                    word.text = stripped.to_owned();
                }
            }
        } else {
            i += 1;
        }
    }
    words
}

fn text(words: &[Word]) -> String {
    words
        .iter()
        .map(|word| word.text.as_str())
        .collect::<Vec<_>>()
        .join(" ")
        .trim()
        .to_owned()
}

fn segments(words: &[Word]) -> Vec<Value> {
    let mut out = Vec::new();
    let mut start = 0;
    let mut push = |line: &[Word]| {
        out.push(json!({"text": text(line), "start": line[0].start, "end": line.iter().map(|w| w.end).fold(f64::NEG_INFINITY, f64::max)}));
    };
    for (i, word) in words.iter().enumerate() {
        if i > start {
            let end = words[i - 1].end;
            if word.start - end > 0.8 || i - start >= 24 || end - words[start].start > 12.0 {
                push(&words[start..i]);
                start = i;
            }
        }
        if word
            .text
            .trim_end_matches(['\'', '"', '”', '’', ')'])
            .ends_with(['.', '!', '?', '…'])
        {
            push(&words[start..=i]);
            start = i + 1;
        }
    }
    if start < words.len() {
        push(&words[start..]);
    }
    out
}

pub(crate) fn render_vibevoice(chunks: &[(f64, f64, String)]) -> Value {
    let mut timed = Vec::new();
    for (start, end, text) in chunks {
        let count = text.chars().count() as f64;
        timed.extend(
            text.chars()
                .enumerate()
                .map(|(i, c)| (c, start + (end - start) * (i as f64 + 0.5) / count)),
        );
    }
    let mut words = Vec::new();
    let mut i = 0;
    while i < timed.len() {
        if timed[i].0.is_whitespace() {
            i += 1;
            continue;
        }
        if let Some(end) = skip_tag(&timed, i) {
            i = end;
            continue;
        }
        let start = i;
        let mut word = String::new();
        while i < timed.len() && !timed[i].0.is_whitespace() && skip_tag(&timed, i).is_none() {
            word.push(timed[i].0);
            i += 1;
        }
        words.push(Word {
            text: word,
            start: timed[start].1,
            end: timed[i - 1].1,
        });
    }
    let cleaned = clean(words);
    json!({"text": text(&cleaned), "segments": segments(&cleaned)})
}

fn skip_tag(chars: &[(char, f64)], start: usize) -> Option<usize> {
    if chars[start].0 == '[' {
        return chars[start + 1..]
            .iter()
            .position(|&(c, _)| c == ']')
            .map(|i| start + i + 2);
    }
    let tail = &chars[start..];
    if tail.len() < 7
        || !tail
            .iter()
            .zip("speaker".chars())
            .all(|(&(a, _), b)| a.eq_ignore_ascii_case(&b))
    {
        return None;
    }
    let mut i = 7;
    let spaces = |i: &mut usize| {
        while tail.get(*i).is_some_and(|&(c, _)| c.is_whitespace()) {
            *i += 1;
        }
    };
    spaces(&mut i);
    let begin = i;
    while tail.get(i).is_some_and(|&(c, _)| c.is_ascii_digit()) {
        i += 1;
    }
    if i == begin {
        return None;
    }
    spaces(&mut i);
    tail.get(i)
        .filter(|&&(c, _)| c == ':')
        .map(|_| start + i + 1)
}

pub(crate) fn render(chunks: Vec<vis_inference_ffi::Chunk>) -> Result<Value, String> {
    let mut decoded = Vec::new();
    let mut untimed = String::new();
    for chunk in chunks {
        let result: Value =
            serde_json::from_str(&chunk.json).map_err(|_| "Invalid transcript from Parakeet")?;
        decoded.extend(words(&result, chunk.offset));
        if let Some(line) = result["text"].as_str() {
            untimed.push(' ');
            untimed.push_str(line);
        }
    }
    let cleaned = clean(decoded);
    let transcript = if cleaned.is_empty() {
        text(&clean(
            untimed
                .split_whitespace()
                .map(|text| Word {
                    text: text.into(),
                    start: 0.0,
                    end: 0.0,
                })
                .collect(),
        ))
    } else {
        text(&cleaned)
    };
    Ok(json!({"text": transcript, "segments": segments(&cleaned)}))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn timed_stutters_keep_the_surviving_words_in_place() {
        let row = render(vec![vis_inference_ffi::Chunk {
            offset: 2.0,
            json: json!({
                "tokens": ["▁Um", "▁I", "▁I", "▁trans", "cribe", ".", "▁Hello", "!"],
                "timestamps": [0., 0.25, 0.5, 0.75, 1., 1.25, 2.5, 2.75],
                "durations": [0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25]
            })
            .to_string(),
        }])
        .unwrap();
        assert_eq!(row["text"], "I transcribe. Hello!");
        assert_eq!(
            row["segments"],
            json!([
                {"text":"I transcribe.", "start":2.25, "end":3.5},
                {"text":"Hello!", "start":4.5, "end":5.0}
            ])
        );
    }

    #[test]
    fn cleanup_can_use_plain_text_when_times_are_absent() {
        let row = render(vec![vis_inference_ffi::Chunk {
            offset: 0.0,
            json: json!({"text":"Um, you know, I mean, we we did it!"}).to_string(),
        }])
        .unwrap();
        assert_eq!(row, json!({"text":"we did it!", "segments": []}));
    }
}
