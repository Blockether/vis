use serde_json::{Value, json};

struct Word {
    text: String,
    start: f64,
    end: f64,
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

pub(crate) fn render_timed(chunks: &[(f64, f64, String)]) -> Value {
    let mut cleaned = Vec::new();
    for (start, end, text) in chunks {
        let count = text.chars().count() as f64;
        let timed = text
            .chars()
            .enumerate()
            .map(|(i, c)| (c, start + (end - start) * (i as f64 + 0.5) / count))
            .collect::<Vec<_>>();
        cleaned.extend(clean(words(&timed)));
    }
    json!({"text": text(&cleaned), "segments": segments(&cleaned)})
}

fn words(timed: &[(char, f64)]) -> Vec<Word> {
    let mut words = Vec::new();
    let mut i = 0;
    while i < timed.len() {
        if timed[i].0.is_whitespace() {
            i += 1;
            continue;
        }
        if let Some(end) = skip_tag(timed, i) {
            i = end;
            continue;
        }
        let start = i;
        let mut word = String::new();
        while i < timed.len() && !timed[i].0.is_whitespace() && skip_tag(timed, i).is_none() {
            word.push(timed[i].0);
            i += 1;
        }
        words.push(Word {
            text: word,
            start: timed[start].1,
            end: timed[i - 1].1,
        });
    }
    words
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn separate_windows_keep_words_and_repeated_speech_after_a_pause() {
        let row = render_timed(&[(1.0, 2.0, "Tak".into()), (8.0, 9.0, "Tak".into())]);
        assert_eq!(row["text"], "Tak Tak");
        assert!(row["segments"][1]["start"].as_f64().unwrap() >= 8.0);
    }

    #[test]
    fn timed_stutters_drop_and_sentences_split() {
        let row = render_timed(&[(2.0, 4.0, "Um I I transcribe. Hello!".into())]);
        assert_eq!(row["text"], "I transcribe. Hello!");
        let segments = row["segments"].as_array().unwrap();
        assert_eq!(segments.len(), 2);
        assert_eq!(segments[0]["text"], "I transcribe.");
        assert!(segments[0]["start"].as_f64().unwrap() >= 2.0);
        assert!(segments[1]["end"].as_f64().unwrap() <= 4.0);
    }

    #[test]
    fn cleanup_drops_fillers() {
        let row = render_timed(&[(0.0, 3.0, "Um, you know, I mean, we we did it!".into())]);
        assert_eq!(row["text"], "we did it!");
    }
}
