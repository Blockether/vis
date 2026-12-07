//! Publish hit regions only after the complete frame has painted.

use ratatui::layout::{Position, Rect};
use std::collections::HashSet;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Action {
    Help,
    CopyId(String),
    SwitchSession(String),
    Model,
    Reasoning,
    ThinkingSummary,
    RemoveAttachment(String),
    InspectAttachment(String),
    Transcript(crate::transcript::Target),
    Dock(crate::agent_team::dock::Action),
    Background,
    Toast {
        id: String,
        action: crate::agent_team::toasts::ToastAction,
    },
    Live {
        id: String,
        action: crate::live_views::paint::Action,
    },
    Feature {
        kind: String,
        payload: String,
    },
    QueueSend {
        session: String,
        turn: String,
    },
    QueueEdit {
        session: String,
    },
    QueueSendAll {
        session: String,
    },
    QueueResume {
        session: String,
    },
    QueueEditRow {
        session: String,
        key: String,
    },
    QueueFocus {
        session: String,
        index: usize,
    },
    QueueRemove {
        session: String,
        key: String,
    },
}

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub enum Disclosure {
    QueueSend {
        session: String,
        turn: String,
    },
    QueueSendAll {
        session: String,
    },
    Details {
        session: String,
        node: String,
    },
    ActivityPage {
        session: String,
        history: String,
        after: Option<String>,
    },
    ActivitySearch {
        session: String,
        history: String,
    },
    File {
        session: String,
        url: String,
    },
    LiveArtifact {
        session: String,
        iteration: String,
        index: usize,
        receipt: bool,
    },
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Region {
    pub bounds: Rect,
    pub action: Action,
    pub disclosure: Option<Disclosure>,
    pub enabled: bool,
}

#[derive(Debug, Default)]
pub struct HitMap {
    current: Vec<Region>,
    staged: Vec<Region>,
}

impl HitMap {
    pub fn begin_frame(&mut self) {
        self.staged.clear();
    }

    pub fn register(&mut self, bounds: Rect, action: Action) {
        self.push(Region {
            bounds,
            action,
            disclosure: None,
            enabled: true,
        });
    }

    pub fn push(&mut self, region: Region) {
        if !region.bounds.is_empty() {
            self.staged.push(region);
        }
    }

    pub fn commit_frame(&mut self) {
        std::mem::swap(&mut self.current, &mut self.staged);
        self.staged.clear();
    }

    pub fn hit(&self, pos: Position) -> Option<&Region> {
        self.current
            .iter()
            .rev()
            .find(|region| region.bounds.contains(pos))
    }

    pub fn current(&self) -> &[Region] {
        &self.current
    }

    pub(super) fn staging(&self) -> &[Region] {
        &self.staged
    }

    pub fn labels(&self) -> impl Iterator<Item = (char, &Region)> {
        let mut seen = HashSet::new();
        // Use the committed paint order: transcript disclosures, then queue controls.
        "asdfghjklqwertyuiopzxcvbnm"
            .chars()
            .zip(self.current.iter().filter(move |r| {
                r.disclosure
                    .as_ref()
                    .is_some_and(|target| seen.insert(target))
            }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn latest_region_wins_only_after_commit() {
        let mut map = HitMap::default();
        let bounds = Rect::new(1, 2, 4, 1);
        map.register(bounds, Action::Help);
        assert_eq!(map.hit(Position::new(1, 2)), None);
        map.commit_frame();
        map.begin_frame();
        map.register(bounds, Action::Help);
        map.register(bounds, Action::Model);
        assert_eq!(map.hit(Position::new(4, 2)).unwrap().action, Action::Help);
        map.commit_frame();
        assert_eq!(map.hit(Position::new(4, 2)).unwrap().action, Action::Model);
        assert_eq!(map.hit(Position::new(5, 2)), None);
    }

    #[test]
    fn keyboard_labels_follow_paint_order_and_deduplicate_by_target() {
        let mut map = HitMap::default();
        for (x, url) in ["one", "one", "two"].into_iter().enumerate() {
            map.push(Region {
                bounds: Rect::new(x as u16, 0, 1, 1),
                action: Action::Help,
                disclosure: Some(Disclosure::File {
                    session: "s".into(),
                    url: url.into(),
                }),
                enabled: true,
            });
        }
        map.commit_frame();
        assert_eq!(
            map.labels()
                .map(|(key, r)| (key, r.bounds.x))
                .collect::<Vec<_>>(),
            [('a', 0), ('s', 2)]
        );
    }

    #[test]
    fn paging_labels_distinguish_the_cursor_and_keep_the_application_alphabet() {
        let mut map = HitMap::default();
        let mut push = |x, disclosure| {
            map.push(Region {
                bounds: Rect::new(x, 0, 1, 1),
                action: Action::Help,
                enabled: true,
                disclosure: Some(disclosure),
            })
        };
        push(
            0,
            Disclosure::Details {
                session: "s".into(),
                node: "n".into(),
            },
        );
        for (x, cursor) in [(1, "32"), (2, "0"), (3, "32")] {
            push(
                x,
                Disclosure::ActivityPage {
                    session: "s".into(),
                    history: "1".into(),
                    after: Some(cursor.into()),
                },
            );
        }
        for x in 4..40 {
            push(
                x,
                Disclosure::Details {
                    session: "s".into(),
                    node: x.to_string(),
                },
            );
        }
        map.commit_frame();
        let labels = map
            .labels()
            .map(|(key, r)| (key, r.bounds.x))
            .collect::<Vec<_>>();
        assert_eq!(&labels[..4], &[('a', 0), ('s', 1), ('d', 2), ('f', 4)]);
        assert_eq!(labels.len(), 26);
    }
}
