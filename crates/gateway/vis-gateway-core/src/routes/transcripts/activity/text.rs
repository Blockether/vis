use vis_contract::activity::{Content, DiffLineKind, Evidence, Projection, Row, Section};

fn tally(tally: &vis_contract::activity::ContentTally) -> String {
    let segments = &tally.segments;
    let labels = segments.iter().map(|s| format!("{} {}", s.count, s.label));
    let labels = labels.collect::<Vec<_>>().join(" · ");
    let sum = segments
        .iter()
        .map(|s| s.count)
        .fold(0, u64::saturating_add);
    match tally.total {
        Some(total) => format!("{labels} ({sum} of {total})"),
        None => labels,
    }
}

fn content(block: &Content) -> String {
    let file = |kind, label, id| format!("{kind}: {label} ({id})");
    match block {
        Content::Heading { text } | Content::Text { text } | Content::Markdown { text } => {
            text.clone()
        }
        Content::Code(code) => code.text.clone(),
        Content::Diff(diff) => diff.text.clone(),
        Content::Tally(counts) => tally(counts),
        Content::Compare { rows } => lines(rows, |row| format!("{}: {}", row.label, row.text)),
        Content::Steps { steps } => lines(steps, |step| {
            let detail = step.detail.as_ref().map(|detail| format!(" · {detail}"));
            let tone = step.tone.wire();
            format!("{}: {tone}{}", step.label, detail.unwrap_or_default())
        }),
        Content::Badge { badges } => {
            let labels = badges.iter().map(|badge| badge.label.as_str());
            labels.collect::<Vec<_>>().join(" · ")
        }
        Content::Table(table) => {
            let rows = std::iter::once(&table.columns).chain(&table.rows);
            lines(rows, |cells| cells.join("\t"))
        }
        Content::Image {
            label,
            attachment_id,
        } => file("image", label, attachment_id),
        Content::Video {
            label,
            attachment_id,
        } => file("video", label, attachment_id),
        Content::Audio {
            label,
            attachment_id,
        } => file("audio", label, attachment_id),
        Content::File {
            label,
            attachment_id,
        } => file("file", label, attachment_id),
        Content::Progress(progress) => match (progress.value, progress.total) {
            (None, _) => progress.label.clone(),
            (Some(value), total) => {
                let total = total.map(|total| total.to_string()).unwrap_or_default();
                format!("{}: {value}/{total}", progress.label)
            }
        },
        Content::Terminal(terminal) => {
            let mut out = format!("$ {}", terminal.command.join(" "));
            if let Some(missed) = terminal.omitted_lines.filter(|n| *n > 0) {
                out.push_str(&format!("\n… {missed} earlier lines"));
            }
            for line in &terminal.lines {
                out.push('\n');
                out.push_str(&line.text);
            }
            out
        }
    }
}

fn lines<T>(rows: impl IntoIterator<Item = T>, text: impl Fn(T) -> String) -> String {
    rows.into_iter().map(text).collect::<Vec<_>>().join("\n")
}

fn evidence(evidence: &Evidence) -> String {
    let (text, diff, is_truncated, is_redacted) = match evidence {
        Evidence::Arguments { text } => return format!("arguments:\n{text}"),
        Evidence::Result { text } => return format!("result:\n{text}"),
        Evidence::Error { text } => return format!("error:\n{text}"),
        Evidence::Diff {
            text,
            lines,
            is_truncated,
            is_redacted,
            ..
        } => (text, lines, *is_truncated, *is_redacted),
    };
    let mut out = format!("diff:\n{text}");
    for line in diff {
        out.push('\n');
        out.push_str(match line.kind {
            DiffLineKind::Addition => "+",
            DiffLineKind::Deletion => "-",
            DiffLineKind::Context => " ",
            DiffLineKind::Header | DiffLineKind::Hunk => "",
        });
        out.push_str(&line.text);
    }
    if is_truncated {
        out.push_str("\nDiff truncated");
    }
    if is_redacted {
        out.push_str("\nDiff redacted");
    }
    out
}

/// The outer names of a headline and the headline.
fn title(trail: Option<&Vec<String>>, headline: &str) -> String {
    let trail = trail.into_iter().flatten().map(String::as_str);
    let names = trail.chain(std::iter::once(headline));
    names.collect::<Vec<_>>().join(" › ")
}

fn section(section: &Section) -> impl Iterator<Item = String> {
    let title = title(section.trail.as_ref(), &section.headline);
    let head = [title, section.summary.clone()];
    head.into_iter().chain(section.content.iter().map(content))
}

fn details(row: &Row) -> Vec<String> {
    let mut out = vec![row.summary.clone()];
    let result = row.result_summary.as_ref();
    out.extend(result.map(|text| format!("Result: {text}")));
    let error = row.error_summary.as_ref();
    out.extend(error.map(|text| format!("Error: {text}")));
    let resources = row.resources.iter();
    out.extend(resources.map(|named| format!("{}: {}", named.r#type, named.id)));
    out.extend(row.evidence.iter().map(evidence));
    if let Some(view) = &row.presentation {
        out.push(title(view.trail.as_ref(), &view.headline));
        out.push(view.summary.clone());
        out.extend(view.aside.clone());
        let outcome = view.outcome.as_ref();
        out.extend(outcome.map(|outcome| format!("→ {outcome}")));
        out.extend(view.content.iter().map(content));
        out.extend(view.sections.iter().flatten().flat_map(section));
    }
    if row.is_truncated == Some(true) {
        out.push("Details truncated".into());
    }
    out
}

fn ordered(rows: &[Row]) -> Vec<&Row> {
    let mut rows: Vec<_> = rows.iter().collect();
    rows.sort_by_key(|row| row.sequence);
    rows
}

fn row_text(out: &mut String, row: &Row, depth: usize) {
    let indent = "  ".repeat(depth);
    let state = row.state.wire();
    out.push_str(&format!("{indent}{} [{state}]", row.operation));
    if let Some(ms) = row.duration_ms {
        out.push_str(&format!(" ({ms}ms)"));
    }
    for text in details(row).into_iter().filter(|s| !s.trim().is_empty()) {
        for line in text.split('\n') {
            out.push_str(&format!("\n{indent}  {line}"));
        }
    }
    for child in ordered(row.children.as_deref().unwrap_or_default()) {
        out.push_str("\n\n");
        row_text(out, child, depth + 1);
    }
}

pub(super) fn chunk(page: &Projection, header: bool) -> Vec<u8> {
    let mut out = if header {
        "ACTIVITY".to_owned()
    } else {
        String::new()
    };
    for row in ordered(&page.rows) {
        out.push_str("\n\n");
        row_text(&mut out, row, 0);
    }
    out.into_bytes()
}
