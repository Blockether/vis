use super::*;
use std::collections::{BTreeMap, BTreeSet};
use vis_contract::activity::{Content, Section};

/// What the first row of a group says of the whole group.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub(super) struct Head {
    operation: Option<String>,
    summary: Option<String>,
    #[serde(deserialize_with = "or_default")]
    summary_format: Option<TextFormat>,
    result_summary: Option<String>,
    #[serde(deserialize_with = "or_default")]
    result_format: Option<TextFormat>,
}

pub(super) struct Record {
    pub(super) extension: Option<String>,
    pub(super) head: Head,
    pub(super) row: Row,
}

impl Record {
    fn handle(&self) -> Option<(Option<&str>, &str)> {
        let id = self.row.handle_id.as_deref()?;
        Some((self.extension.as_deref(), id))
    }

    fn token(&self) -> Option<&str> {
        let is_observation = self.row.presenter == Presenter::Observation;
        self.row.group_token.as_deref().filter(|_| is_observation)
    }
}

fn unique<T: PartialEq>(values: impl IntoIterator<Item = T>) -> Vec<T> {
    let mut list = Vec::new();
    for value in values {
        if !list.contains(&value) {
            list.push(value);
        }
    }
    list
}

fn text(text: &str) -> Option<Content> {
    let text = Some(text).filter(|text| !text.is_empty())?;
    Some(Content::Text { text: text.into() })
}

/// What a row of a receipt shows: its content, else its summaries.
fn shown(row: &Row) -> Vec<Content> {
    let view = row.presentation.as_ref();
    if let Some(view) = view.filter(|view| !view.content.is_empty()) {
        return view.content.clone();
    }
    let summary = view.and_then(|view| text(&view.summary));
    let result = row.result_summary.as_deref().and_then(text);
    summary.into_iter().chain(result).collect()
}

/// The last row of a handle, with the distinct details and errors of the rows before it.
fn receipt(previous: &[&Record], current: &Row) -> Presentation {
    let previous = || previous.iter().map(|record| &record.row);
    let views = || previous().filter_map(|row| row.presentation.as_ref());
    let mut latest = current.presentation.clone().unwrap_or_else(|| {
        let headline = views()
            .next_back()
            .map_or("Activity", |view| &view.headline);
        let summary = current.result_summary.as_ref();
        let summary = summary.unwrap_or(&current.summary).clone();
        Presentation::new(headline.into(), summary, Vec::new())
    });
    let mut visible = latest.content.clone();
    visible.extend(text(&latest.summary));
    visible.extend(current.result_summary.as_deref().and_then(text));
    let older = previous().flat_map(shown);
    let older = unique(older.filter(|content| !visible.contains(content)));
    let mut sections = latest.sections.take().unwrap_or_default();
    let old_sections = views().flat_map(|view| view.sections.iter().flatten());
    let old_sections = old_sections.filter(|section| !sections.contains(section));
    let old_sections = unique(old_sections.cloned());
    let all = previous().chain([current]);
    let errors = unique(all.filter_map(|row| text(row.error_summary.as_deref()?)));
    if current.state == State::Failed {
        latest.headline = "Activity failed".into();
        let error = current.error_summary.as_ref();
        latest.summary = error.unwrap_or(&current.summary).clone();
    }
    if !older.is_empty() {
        let summary = format!("{} distinct items", older.len());
        sections.push(Section::new("Earlier details".into(), summary, older));
    }
    sections.extend(old_sections);
    if !errors.is_empty() {
        let summary = format!("{} distinct errors", errors.len());
        sections.push(Section::new("Errors".into(), summary, errors));
    }
    latest.sections = Some(sections).filter(|sections| !sections.is_empty());
    latest
}

/// One row for `rows`, with the rows as its children: the updates of one handle, or observations
/// that follow each other.
fn grouped(rows: &[&Record], is_observation: bool) -> Option<Row> {
    let Record { head, row, .. } = rows.first()?;
    let (last, previous) = rows.split_last()?;
    let view = (!is_observation).then(|| receipt(previous, &last.row));
    let state = if is_observation {
        [State::Failed, State::Cancelled, State::Running]
            .into_iter()
            .find(|state| rows.iter().any(|record| record.row.state == *state))
            .unwrap_or(State::Succeeded)
    } else {
        last.row.state
    };
    let (operation, summary) = if is_observation {
        let operation = head.operation.as_deref().unwrap_or("observations");
        let count = format!("observations · {} operations", rows.len());
        (operation, count)
    } else {
        (row.operation.as_str(), row.summary.clone())
    };
    let shown = view.as_ref().map(|view| &view.summary);
    let shown = shown.filter(|summary| !summary.is_empty());
    let resources = rows.iter().flat_map(|record| &record.row.resources);
    let mut resources = unique(resources.cloned());
    resources.truncate(RESOURCES);
    let durations = rows.iter().filter_map(|record| record.row.duration_ms);
    let token = row.group_token.as_ref().unwrap_or(&row.id);
    let mut group = Row {
        id: format!("group-{token}"),
        sequence: row.sequence,
        presenter: row.presenter,
        state,
        resources,
        duration_ms: durations.reduce(u64::saturating_add),
        summary_format: head.summary_format,
        result_summary: head.result_summary.clone(),
        result_format: head.result_format,
        children: Some(rows.iter().map(|record| record.row.clone()).collect()),
        handle_id: row.handle_id.clone().filter(|_| !is_observation),
        ..Row::quiet(
            operation.into(),
            row.signal,
            shown.or(head.summary.as_ref()).cloned().unwrap_or(summary),
        )
    };
    if view.is_none() {
        group.fallback = Some(fallback(&group));
    }
    group.presentation = view;
    Some(group)
}

pub(super) fn rows<'a>(rows: impl Iterator<Item = &'a Record>) -> Vec<Row> {
    let rows = rows.collect::<Vec<_>>();
    let mut by_handle = BTreeMap::<_, Vec<_>>::new();
    for row in &rows {
        if let Some(key) = row.handle() {
            by_handle.entry(key).or_default().push(*row);
        }
    }
    let mut emitted = BTreeSet::new();
    let mut result = Vec::new();
    let mut iter = rows.into_iter().peekable();
    while let Some(row) = iter.next() {
        if let Some(key) = row.handle()
            && let Some(members) = by_handle.get(&key)
            && members.len() > 1
            && !members.iter().all(|r| r.row.presenter == Presenter::Shell)
        {
            if emitted.insert(key) {
                result.extend(grouped(members, false));
            }
        } else if let Some(token) = row.token() {
            let mut members = vec![row];
            while let Some(peer) = iter
                .peek()
                .copied()
                .filter(|r| r.token() == Some(token) && r.handle().is_none())
            {
                members.push(peer);
                iter.next();
            }
            if members.len() > 1 {
                result.extend(grouped(&members, true));
            } else {
                result.push(row.row.clone());
            }
        } else {
            result.push(row.row.clone());
        }
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(sequence: u64, state: State, summary: &str) -> Record {
        let quiet = Row::quiet("cat".into(), Signal::Observation, summary.into());
        Record {
            extension: None,
            head: Head::default(),
            row: Row {
                id: format!("row-{sequence}"),
                sequence,
                state,
                ..quiet
            },
        }
    }

    fn observation(sequence: u64, state: State, summary: &str) -> Record {
        let mut record = record(sequence, state, summary);
        record.row.presenter = Presenter::Observation;
        record.row.group_token = Some("find".into());
        record
    }

    fn update(sequence: u64, state: State, summary: &str) -> Record {
        let mut record = record(sequence, state, summary);
        record.row.handle_id = Some("run".into());
        record
    }

    #[test]
    fn groups_observations_and_handle_updates_without_losing_evidence() {
        let projection = rows(
            [
                observation(1, State::Succeeded, "first"),
                observation(2, State::Failed, "second"),
                update(3, State::Running, "start"),
                update(4, State::Succeeded, "end"),
            ]
            .iter(),
        );
        let [found, run] = &projection[..] else {
            panic!("expected two groups: {projection:?}");
        };
        let children = |group: &Row| -> Vec<String> {
            let rows = group.children.iter().flatten();
            rows.map(|row| row.summary.clone()).collect()
        };
        assert_eq!(found.id, "group-find");
        assert_eq!(found.state, State::Failed);
        assert_eq!(children(found), ["first", "second"]);
        assert_eq!(run.state, State::Succeeded);
        assert_eq!(run.presentation.as_ref().unwrap().summary, "end");
        assert_eq!(children(run), ["start", "end"]);
    }

    // Clients show 0 ms as a measured time, so a group without one must not have it.
    #[test]
    fn a_group_has_the_time_of_its_rows_and_none_without_one() {
        let time = |first: Option<u64>, second: Option<u64>| {
            let mut records = [
                observation(1, State::Succeeded, "first"),
                observation(2, State::Succeeded, "second"),
            ];
            records[0].row.duration_ms = first;
            records[1].row.duration_ms = second;
            rows(records.iter())[0].duration_ms
        };
        assert_eq!(time(None, None), None);
        assert_eq!(time(Some(0), None), Some(0));
        assert_eq!(time(Some(2), Some(3)), Some(5));
    }
}
