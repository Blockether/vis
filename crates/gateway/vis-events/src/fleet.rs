use crate::Payload;
use std::collections::BTreeMap;
use vis_contract::event::{SessionStatus, ViewClosed, ViewOpened};

/// The running turn and the open questions of each busy session.
#[derive(Debug, Default)]
pub struct Fleet {
    rows: BTreeMap<String, Busy>,
}

#[derive(Debug, Default)]
struct Busy {
    turn: Option<String>,
    questions: Vec<Question>,
}

/// A question to the user. A subagent asks in the session of its leader.
#[derive(Debug)]
struct Question {
    view: String,
    asker: String,
}

impl Fleet {
    pub fn open_questions(&self, sid: &str) -> usize {
        self.rows.get(sid).map_or(0, |row| row.questions.len())
    }

    fn status(&self, sid: &str) -> SessionStatus {
        let turn = self.rows.get(sid).and_then(|row| row.turn.as_deref());
        let questions = self.open_questions(sid);
        SessionStatus {
            is_live: turn.is_some(),
            is_awaiting_input: questions > 0,
            awaiting_input_count: questions as u64,
            current_turn_id: turn.map(Into::into),
        }
    }

    /// Apply an event of the session `sid`. Return the statuses that changed.
    pub fn apply(&mut self, sid: &str, payload: &Payload) -> Vec<(String, SessionStatus)> {
        if let Some(end) = payload.turn_end() {
            self.end_turn(sid, end.turn_id.as_str())
        } else if let Payload::TurnStarted(start) = payload {
            let turn = start.turn_id.as_str().to_owned();
            self.change(sid, |row| row.turn = Some(turn))
        } else if let Payload::ViewOpen(opened) = payload
            && let ViewOpened::Input { view_id, view } = &**opened
        {
            let asker = view.session_id.as_ref().map_or(sid, |id| id.as_str());
            let question = Question {
                view: view_id.clone(),
                asker: asker.to_owned(),
            };
            self.change(sid, |row| {
                row.questions.retain(|open| open.view != question.view);
                row.questions.push(question);
            })
        } else if let Payload::ViewClose(closed) = payload
            && let ViewClosed::Input { view_id, .. } = &**closed
        {
            self.change(sid, |row| {
                row.questions.retain(|open| open.view != *view_id)
            })
        } else if let Payload::SessionDeleted(_) = payload {
            self.rows.remove(sid);
            self.drop_questions(sid)
        } else {
            Vec::new()
        }
    }

    fn end_turn(&mut self, sid: &str, turn: &str) -> Vec<(String, SessionStatus)> {
        let running = self.rows.get(sid).and_then(|row| row.turn.as_deref());
        if running.is_some_and(|running| running != turn) {
            return Vec::new();
        }
        let mut changed = self.change(sid, |row| {
            row.turn = None;
            row.questions.retain(|open| open.asker != sid);
        });
        changed.extend(self.drop_questions(sid));
        changed
    }

    /// Nobody can answer a question of `asker` any more.
    fn drop_questions(&mut self, asker: &str) -> Vec<(String, SessionStatus)> {
        let asked = |row: &Busy| row.questions.iter().any(|open| open.asker == asker);
        let rows = self.rows.iter().filter(|(_, row)| asked(row));
        let sids: Vec<_> = rows.map(|(sid, _)| sid.clone()).collect();
        sids.iter()
            .flat_map(|sid| {
                self.change(sid, |row| row.questions.retain(|open| open.asker != asker))
            })
            .collect()
    }

    fn change(&mut self, sid: &str, edit: impl FnOnce(&mut Busy)) -> Vec<(String, SessionStatus)> {
        let before = self.status(sid);
        let mut row = self.rows.remove(sid).unwrap_or_default();
        edit(&mut row);
        if row.turn.is_some() || !row.questions.is_empty() {
            self.rows.insert(sid.to_owned(), row);
        }
        let after = self.status(sid);
        if before == after {
            Vec::new()
        } else {
            vec![(sid.to_owned(), after)]
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};
    use vis_contract::event::Kind;

    fn apply(fleet: &mut Fleet, sid: &str, kind: Kind, body: &Value) -> Vec<(String, bool, u64)> {
        let payload = Payload::read(kind, body).unwrap();
        fleet
            .apply(sid, &payload)
            .into_iter()
            .map(|(sid, status)| {
                assert_eq!(status.is_live, status.current_turn_id.is_some());
                (sid, status.is_live, status.awaiting_input_count)
            })
            .collect()
    }

    fn ask(fleet: &mut Fleet, sid: &str, asker: &str, id: &str) -> Vec<(String, bool, u64)> {
        let mut view = vis_testkit::load_fixture("view")["input"].clone();
        view["id"] = json!(id);
        view["session_id"] = json!(asker);
        let body = json!({"kind": "input", "view_id": id, "view": view});
        apply(fleet, sid, Kind::ViewOpen, &body)
    }

    #[test]
    fn a_turn_and_its_questions_change_the_status_once() {
        let mut fleet = Fleet::default();
        let start = |id: &str| json!({"turn_id": id});
        let end = |id: &str| json!({"turn_id": id, "status": "completed"});
        let live = |sid: &str, count| vec![(sid.to_owned(), true, count)];
        let started = apply(&mut fleet, "leader", Kind::TurnStarted, &start("one"));
        assert_eq!(started, live("leader", 0));
        assert!(apply(&mut fleet, "leader", Kind::TurnStarted, &start("one")).is_empty());
        assert_eq!(ask(&mut fleet, "leader", "leader", "a"), live("leader", 1));
        assert!(ask(&mut fleet, "leader", "leader", "a").is_empty());
        // The end of an older turn changes nothing.
        assert!(apply(&mut fleet, "leader", Kind::TurnCompleted, &end("old")).is_empty());
        assert_eq!(fleet.open_questions("leader"), 1);
        let ended = apply(&mut fleet, "leader", Kind::TurnCompleted, &end("one"));
        assert_eq!(ended, [("leader".to_owned(), false, 0)]);
        assert!(fleet.rows.is_empty());
    }

    /// The leader shows the question of its subagent. Only the subagent takes it back.
    #[test]
    fn the_end_of_a_subagent_removes_its_question_from_the_leader() {
        let mut fleet = Fleet::default();
        apply(
            &mut fleet,
            "leader",
            Kind::TurnStarted,
            &json!({"turn_id": "one"}),
        );
        apply(
            &mut fleet,
            "child",
            Kind::TurnStarted,
            &json!({"turn_id": "two"}),
        );
        ask(&mut fleet, "leader", "child", "a");
        ask(&mut fleet, "leader", "leader", "b");
        let end = json!({"turn_id": "two", "status": "cancelled"});
        let changed = apply(&mut fleet, "child", Kind::TurnCancelled, &end);
        let expected = [
            ("child".to_owned(), false, 0),
            ("leader".to_owned(), true, 1),
        ];
        assert_eq!(changed, expected);
        ask(&mut fleet, "leader", "child", "c");
        let changed = apply(&mut fleet, "child", Kind::SessionDeleted, &json!({}));
        assert_eq!(changed, [("leader".to_owned(), true, 1)]);
    }
}
