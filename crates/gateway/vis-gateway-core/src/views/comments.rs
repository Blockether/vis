//! The threads of an app: the drafts of a person, the messages of both sides, and the comments
//! that a Send of the app or a message of the session takes along.

use super::{
    Edit, Entry, EntryRef, ViewRegistry,
    materialize::{canvas_id, check_node, put_thread},
    node::{Kind, Node, find, flatten},
    ops::{Op, Verb},
};
use crate::{ApiError, Gateway, prompt::blank};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_contract::{
    turns::TurnComment,
    view::{
        Anchor, DraftEntry, LiveView, Submission, SubmissionComment, Thread, ThreadAuthor,
        ThreadAuthorKind, ThreadMessage, ViewEvent, ViewEventKind,
    },
};

/// The most messages of a thread, and the most characters of one text in it.
const fn limits(kind: Kind) -> (usize, usize) {
    if matches!(kind, Kind::Canvas) {
        (50, 4_000)
    } else {
        (200, 20_000)
    }
}

/// The most comments of one message, and of one receipt.
pub(super) const COMMENTS: usize = 200;

/// Where a text goes in its node: a thread, or the line or the item of a new one.
#[derive(Clone, Debug, Default)]
pub(crate) struct Place {
    pub(super) thread_id: Option<String>,
    pub(super) anchor: Option<Anchor>,
    pub(super) item_id: Option<String>,
}

impl Place {
    fn wanted(&self) -> Option<&str> {
        self.thread_id.as_deref().filter(|id| !blank(id))
    }

    /// The thread of `node` at this place, or an empty one that has the id `new_id`.
    fn thread(&self, node: Node<'_>, new_id: String) -> Result<Thread, String> {
        let kind = node.kind();
        if !kind.has_threads() {
            return Err("only a canvas, a diff or a thread node has threads".into());
        }
        let mut threads = Thread::all_of(node.json()).into_iter();
        if let Some(id) = self.wanted() {
            let found = threads.find(|thread| thread.id == id);
            return found.ok_or_else(|| "no such thread".into());
        }
        if kind == Kind::Thread {
            return threads.next().ok_or_else(|| "no such thread".into());
        }
        let mut thread = Thread::new(new_id, Vec::new());
        if kind == Kind::Canvas {
            thread.item_id = Some(self.item(node)?.to_owned());
        } else {
            let anchor = self.anchor.clone();
            thread.anchor = Some(anchor.ok_or("a new diff thread needs an anchor")?);
        }
        Ok(thread)
    }

    /// The item of the canvas `node` that a new thread is about.
    fn item(&self, node: Node<'_>) -> Result<&str, &'static str> {
        let item = self.item_id.as_deref().map(canvas_id);
        let item = item.filter(|item| !item.is_empty());
        let item = item.ok_or("a new canvas thread needs an item id")?;
        let mut cards = node.cards().iter().map(Node::new);
        cards
            .any(|card| card.id() == Some(item))
            .then_some(item)
            .ok_or("the canvas has no item with that id")
    }
}

fn check_text(text: &str, kind: Kind, what: &str) -> Result<(), String> {
    let (_, most) = limits(kind);
    if text.chars().nth(most).is_some() {
        return Err(format!("{what} holds at most {most} characters"));
    }
    Ok(())
}

fn check_room(thread: &Thread, kind: Kind) -> Result<(), String> {
    let (most, _) = limits(kind);
    if thread.messages.len() >= most {
        return Err(format!("this thread holds at most {most} messages"));
    }
    Ok(())
}

/// The thread of a draft, and the change that saves it. A draft that is the same changes nothing.
#[derive(Debug, Default)]
pub(super) struct Saved {
    pub(super) thread_id: Option<String>,
    pub(super) op: Option<Op>,
}

/// Save `body` as the draft of a person. `None` removes the draft. A thread that has no message
/// and no draft goes away. A blank draft in a thread with messages stays: it takes the messages
/// along without a note.
pub(super) fn save_draft(
    node: Node<'_>,
    place: &Place,
    body: Option<&str>,
    new_id: String,
) -> Result<Saved, String> {
    let kind = node.kind();
    let text = body.filter(|text| !blank(text));
    let is_new = kind != Kind::Thread && place.wanted().is_none();
    if text.is_none() && is_new && kind.has_threads() {
        return Ok(Saved::default());
    }
    let before = place.thread(node, new_id)?;
    if let Some(text) = text {
        check_text(text, kind, "a draft")?;
        check_room(&before, kind)?;
    }
    let is_empty = before.messages.is_empty();
    let draft = text.or_else(|| body.filter(|_| !is_empty).map(|_| ""));
    let node_id = node.id().unwrap_or_default();
    let thread_id = Some(before.id.clone());
    let op = if draft == before.draft.as_deref() {
        None
    } else if draft.is_none() && is_empty && kind != Kind::Thread {
        Some(Op::node(
            Verb::Remove,
            node_id,
            [("item_ids", json!([before.id]))],
        ))
    } else {
        let draft = draft.map(str::to_owned);
        Some(Op::thread(node_id, Thread { draft, ..before }))
    };
    Ok(Saved { thread_id, op })
}

/// The thread of `node` with a new message of its owner.
pub(super) fn answer(
    node: Node<'_>,
    place: &Place,
    message: ThreadMessage,
    new_id: String,
) -> Result<Thread, String> {
    let kind = node.kind();
    if blank(&message.body) {
        return Err("a reply needs text".into());
    }
    check_text(&message.body, kind, "a reply")?;
    let mut thread = place.thread(node, new_id)?;
    check_room(&thread, kind)?;
    thread.messages.push(message);
    Ok(thread)
}

/// The messages that a Send makes from the drafts of its nodes.
#[derive(Debug, Default)]
pub(super) struct Posted {
    pub(super) ops: Vec<Op>,
    pub(super) comments: Vec<SubmissionComment>,
}

/// Post each draft of `nodes` with text. A full thread takes no message more, so only the receipt
/// has the comment.
pub(super) fn post_drafts(
    nodes: &[Node<'_>],
    submission_id: &str,
    now: u64,
    new_id: impl Fn() -> Result<String, ApiError>,
) -> Result<Posted, ApiError> {
    let mut posted = Posted::default();
    for node in nodes {
        let node_id = node.id().unwrap_or_default();
        for mut thread in Thread::all_of(node.json()) {
            let Some(body) = thread.draft.take_if(|draft| !blank(draft)) else {
                continue;
            };
            let id = new_id()?;
            posted.comments.push(SubmissionComment {
                anchor: thread.anchor.clone(),
                item_id: thread.item_id.clone(),
                ..SubmissionComment::new(
                    node_id.to_owned(),
                    thread.id.clone(),
                    id.clone(),
                    body.clone(),
                )
            });
            if check_room(&thread, node.kind()).is_ok() {
                let author = ThreadAuthor::new(ThreadAuthorKind::Human);
                thread.messages.push(ThreadMessage {
                    submission_id: Some(submission_id.to_owned()),
                    ..ThreadMessage::new(id, author, body, now)
                });
            }
            posted.ops.push(Op::thread(node_id, thread));
        }
    }
    Ok(posted)
}

/// A new state of one thread.
#[derive(Debug)]
pub(crate) struct ThreadOp {
    pub(super) node_id: String,
    pub(super) change: ThreadChange,
}

#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(super) enum ThreadChange {
    /// The whole thread.
    Whole(Thread),
    /// The thread as its owner knows it. The draft of the person and the stored messages stay.
    Owned(Thread),
    /// Only the resolution, by the owner.
    Resolved(Resolution),
}

#[derive(Debug, Serialize, Deserialize)]
pub(super) struct Resolution {
    id: String,
    is_resolved: bool,
}

impl ThreadOp {
    /// The operation of an owner.
    pub(super) fn read(row: Value) -> Option<Self> {
        #[derive(Deserialize)]
        struct Row {
            node_id: String,
            thread: Value,
        }
        let Row { node_id, thread } = serde_json::from_value(row).ok()?;
        let change = match Thread::deserialize(&thread) {
            Ok(thread) => ThreadChange::Owned(thread),
            Err(_) => ThreadChange::Resolved(serde_json::from_value(thread).ok()?),
        };
        Some(Self { node_id, change })
    }

    /// Put the thread into its node. The operation then has the whole thread for the clients.
    pub(super) fn put(&mut self, node: &mut Value) -> Result<(), String> {
        let reader = Node::new(node);
        let kind = reader.kind();
        if !kind.has_threads() {
            let (id, name) = (&self.node_id, reader.type_name());
            return Err(format!("node {id}: thread does not apply to a {name} node"));
        }
        if kind == Kind::Canvas {
            self.change.trim();
        }
        let held = Thread::all_of(node).into_iter();
        let thread = self.change.whole(held)?;
        if kind == Kind::Thread && Some(thread.id.as_str()) != Node::new(node).id() {
            return Err("a thread patch needs the node id and its messages".into());
        }
        put_thread(node, kind, &thread);
        self.change = ThreadChange::Whole(thread);
        check_node(node, kind, &self.node_id)
    }
}

impl ThreadChange {
    fn trim(&mut self) {
        match self {
            Self::Whole(thread) | Self::Owned(thread) => {
                thread.id = canvas_id(&thread.id).to_owned();
                let item = thread.item_id.as_deref().map(canvas_id);
                thread.item_id = item.map(str::to_owned);
            }
            Self::Resolved(change) => change.id = canvas_id(&change.id).to_owned(),
        }
    }

    fn whole(&self, mut held: impl Iterator<Item = Thread>) -> Result<Thread, String> {
        Ok(match self {
            Self::Whole(thread) => thread.clone(),
            Self::Resolved(change) => {
                let before = held.find(|thread| thread.id == change.id);
                Thread {
                    is_resolved: Some(change.is_resolved),
                    ..before.ok_or("no such thread")?
                }
            }
            Self::Owned(thread) => {
                let before = held.find(|before| before.id == thread.id);
                owned(thread.clone(), before)
            }
        })
    }
}

/// The thread that an owner sent. A stored message keeps its text, and the draft of the person
/// stays: an owner never writes one.
fn owned(sent: Thread, before: Option<Thread>) -> Thread {
    let Some(before) = before else {
        return Thread {
            draft: None,
            ..sent
        };
    };
    let messages = sent.messages.into_iter().map(|new| {
        let stored = before.messages.iter().find(|old| old.id == new.id);
        stored.cloned().unwrap_or(new)
    });
    Thread {
        id: sent.id,
        messages: messages.collect(),
        anchor: sent.anchor.or(before.anchor),
        item_id: sent.item_id.or(before.item_id),
        is_resolved: sent.is_resolved.or(before.is_resolved),
        draft: before.draft,
    }
}

/// The saved drafts that a message of the session takes along.
pub(crate) struct Comments {
    /// What the agent reads.
    pub(crate) text: String,
    drafts: Vec<(EntryRef, DraftEntry)>,
}

impl ViewRegistry {
    /// The drafts of the open apps of the session `sid` that `refs` name. A draft that is gone
    /// gives nothing, so a client can send the same message again.
    pub(crate) async fn comments(
        &self,
        gw: &Gateway,
        sid: &str,
        refs: &[TurnComment],
    ) -> Result<Option<Comments>, ApiError> {
        let refs = refs.get(..COMMENTS).unwrap_or(refs);
        let mut texts = Vec::new();
        let mut drafts = Vec::new();
        for (at, first) in refs.iter().enumerate() {
            let id = &first.view_id;
            let is_seen = |earlier: &TurnComment| earlier.view_id == *id;
            if refs.iter().take(at).any(is_seen) {
                continue;
            }
            let Some(entry) = self.load(gw, Some(sid), id).await? else {
                continue;
            };
            let taken = entry.take_drafts(refs);
            texts.extend(taken.0);
            drafts.extend(taken.1.into_iter().map(|draft| (entry.clone(), draft)));
        }
        let text = texts.join("\n\n");
        Ok((!drafts.is_empty()).then_some(Comments { text, drafts }))
    }

    /// Remove the drafts that a message took. A draft that the person changed since then stays.
    pub(crate) async fn clear_comments(&self, gw: &Gateway, comments: Comments) {
        for (entry, draft) in comments.drafts {
            let make = |view: &LiveView| {
                let node = find(&view.nodes, &draft.node_id);
                Ok(node.and_then(|node| removal(node, &draft)))
            };
            // The turn has the comment. A draft that stays is only shown again.
            drop(self.edit(gw, &entry, make).await);
        }
    }
}

fn removal(node: Node<'_>, draft: &DraftEntry) -> Option<Edit> {
    let mut threads = Thread::all_of(node.json()).into_iter();
    let thread = threads.find(|thread| thread.id == draft.thread_id)?;
    if thread.draft.as_ref() != Some(&draft.body) {
        return None;
    }
    let place = Place {
        thread_id: Some(thread.id),
        ..Place::default()
    };
    let saved = save_draft(node, &place, None, String::new()).ok()?;
    let mut event = ViewEvent::of(ViewEventKind::Draft);
    event.node_id = Some(draft.node_id.clone());
    event.thread_id = saved.thread_id;
    event.item_id.clone_from(&draft.item_id);
    event.is_removed = Some(true);
    Some(Edit {
        ops: vec![saved.op?],
        event: Some(event),
    })
}

impl Entry {
    /// The drafts that `refs` name, and what the agent reads about them.
    fn take_drafts(&self, refs: &[TurnComment]) -> (Option<String>, Vec<DraftEntry>) {
        let row = self.record.lock();
        if row.result.is_some() || !row.view.is_app() {
            return (None, Vec::new());
        }
        let mut lines = vec![format!("Comments in {}:", row.view.title)];
        let mut drafts = row.view.drafts();
        drafts.retain(|draft| {
            let mut refs = refs.iter().filter(|named| named.view_id == self.id);
            let named = refs.find(|named| {
                (&named.node_id, &named.thread_id) == (&draft.node_id, &draft.thread_id)
            });
            lines.extend(named.map(|named| line(&row.view, draft, named.reference.as_deref())));
            named.is_some()
        });
        ((!drafts.is_empty()).then(|| lines.join("\n")), drafts)
    }
}

/// A draft as one item of the list in a message. `reference` is its marker in the text.
fn line(view: &LiveView, draft: &DraftEntry, reference: Option<&str>) -> String {
    let indent = |text: &str| text.trim().replace('\n', "\n  ");
    let marker = reference.map(|text| format!("{text} ")).unwrap_or_default();
    let place = match (&draft.item_id, &draft.anchor) {
        (Some(id), _) => format!("canvas item {}", item_title(view, draft, id)),
        (None, Some(anchor)) => anchor_text(anchor),
        (None, None) => "the thread".to_owned(),
    };
    let quote = draft.quote.as_deref().filter(|quote| !blank(quote));
    match quote {
        None => format!("- {marker}{place}: {}", indent(&draft.body)),
        Some(quote) if blank(&draft.body) => format!("- {marker}{place}: {}", indent(quote)),
        Some(quote) => format!(
            "- {marker}{place}: {}\n  About: {}",
            indent(&draft.body),
            indent(quote)
        ),
    }
}

fn item_title<'a>(view: &'a LiveView, draft: &DraftEntry, id: &'a str) -> &'a str {
    let node = find(&view.nodes, &draft.node_id);
    let cards = node.map(Node::cards).unwrap_or_default().iter();
    let mut cards = cards.map(Node::new);
    let card = cards.find(|card| card.id() == Some(id));
    card.and_then(Node::title).unwrap_or(id)
}

/// A path and a line, a range of lines, or a range across the two sides of a diff.
fn anchor_text(anchor: &Anchor) -> String {
    let Anchor {
        path, side, line, ..
    } = anchor;
    match (anchor.start_line, anchor.start_side) {
        (Some(start), Some(from)) if from != *side => {
            format!("{path}:{} {start} to {} {line}", from.wire(), side.wire())
        }
        (Some(start), _) if start != *line => format!("{path}:{start}-{line}"),
        _ => format!("{path}:{line}"),
    }
}

/// What the agent reads about the Send of an app: its comments and its values.
pub(super) fn send_text(view: &LiveView, send: &Submission) -> String {
    let mut lines = vec![format!("Sent from the app {}:", view.title)];
    lines.extend(send.comments.iter().flatten().map(|comment| {
        let (node_id, thread_id) = (comment.node_id.clone(), comment.thread_id.clone());
        let draft = DraftEntry {
            anchor: comment.anchor.clone(),
            item_id: comment.item_id.clone(),
            ..DraftEntry::new(node_id, thread_id, comment.body.clone())
        };
        line(view, &draft, None)
    }));
    lines.extend(send.values.iter().flatten().map(|row| {
        let label = find(&view.nodes, &row.node_id).and_then(Node::label);
        let value = match &row.value {
            Some(Value::String(text)) => text.trim().replace('\n', "\n  "),
            value => json!(value).to_string(),
        };
        format!("- {}: {value}", label.unwrap_or(&row.node_id))
    }));
    lines.join("\n")
}

/// The nodes in the trees `scope` that have threads.
pub(super) fn thread_nodes(scope: &[Value]) -> Vec<Node<'_>> {
    let mut nodes = flatten(scope);
    nodes.retain(|node| node.kind().has_threads());
    nodes
}
