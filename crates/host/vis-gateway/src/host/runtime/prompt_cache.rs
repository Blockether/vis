//! Keep the prompt inputs of each session, so that a turn start and a prompt
//! read do not read skills, guidance, settings or extensions again.
//!
//! A kept part is valid for one generation of the inputs and one set of session
//! facts. The file system watcher, a settings write and an extension reload
//! increment the generation (`host::prompt_watch`). Then a background task
//! builds the parts of the recent sessions again, so that a request seldom waits.

use super::{Installed, host_roots, prompt_inspector::BuiltinGuides};
use crate::host::prompt_watch::{self, Watch};
use std::{
    cell::RefCell,
    collections::HashMap,
    path::PathBuf,
    rc::{Rc, Weak},
    sync::Arc,
    time::{Duration, Instant},
};
use tokio::sync::{OnceCell, mpsc};
use vis_config::ConfigSources;
use vis_core::{
    ApiError,
    store::{SessionFacts, Store},
};
use vis_engine::{context, prompt};
use vis_guest::native::Package;
use vis_tools::native::SkillView;

/// A part that the watcher cannot see is built again after this time.
const UNWATCHED: Duration = Duration::from_secs(2);
/// The most session prompts warmed at gateway start.
const STARTED: u32 = 8;
/// The most skill lists that the cache keeps.
const ROOTS: usize = 16;
/// The most sessions whose parts the cache keeps.
const SESSIONS: usize = 256;
/// The most recent sessions that the background task builds again.
const REBUILT: usize = 4;
/// The background task builds the parts of a session again only when a request
/// used them in this time.
const RECENT: Duration = Duration::from_secs(600);
/// Wait for more changes before a background build.
const QUIET: Duration = Duration::from_millis(25);

/// The prompt parts of one session that do not change between turns.
pub(super) struct Base {
    pub(super) sources: ConfigSources,
    /// Guidance, overrides and the other roots. No standing context.
    pub(super) input: prompt::PromptInput,
    /// The file scope and policy, to index the extension projects.
    pub(super) files: Option<super::prompt_inspector::FileView>,
    pub(super) guides: BuiltinGuides,
    pub(super) skills: Option<SkillView>,
    expires: Option<Instant>,
}

/// The session facts that a kept part depends on.
#[derive(Clone, PartialEq, Eq)]
struct Key {
    generation: u64,
    root: Option<String>,
    runtime: String,
    pin: Option<String>,
    channel: String,
    group: Option<String>,
    project: Option<String>,
    version: i64,
}

impl Key {
    fn new(facts: &SessionFacts) -> Self {
        let s = &facts.session;
        Self {
            generation: prompt_watch::generation(),
            root: facts.root.clone(),
            runtime: s.runtime_id.clone(),
            pin: s.runtime_artifact_digest.clone(),
            channel: s.channel.clone(),
            group: s.group_id.clone(),
            project: s.project_id.clone(),
            version: s.version,
        }
    }
}

type Slot = Rc<OnceCell<Option<Rc<Base>>>>;
/// A selected package and the generation of its selection.
type KeptPin = (u64, Arc<Package>);

struct Entry {
    facts: SessionFacts,
    used: Instant,
    /// At most two parts: the session root and the root of a nested project turn.
    slots: Vec<(Key, Slot)>,
    /// The last rendered prompt of each inspection query.
    rendered: Vec<(Rc<Rendered>, Shown)>,
}

/// A rendered prompt: the JSON bytes with byte estimates and the whole text.
#[derive(Clone)]
pub(super) struct Shown {
    pub(super) bytes: Rc<[u8]>,
    pub(super) whole: Rc<str>,
}

/// The provider, the model and a hash of the whole prompt text.
pub(super) type CountKey = (String, String, u64);
const COUNTS: usize = 16;

/// The inputs of a rendered prompt. Equal inputs give equal bytes.
#[derive(PartialEq)]
pub(super) struct Rendered {
    pub(super) query: prompt::Query,
    pub(super) own: String,
    pub(super) interactive: bool,
    pub(super) variants: Vec<(prompt::Runtime, prompt::PromptInput)>,
}

/// The session root and sources of a skill list, and its generation.
#[derive(PartialEq, Eq)]
pub(super) struct FoundKey {
    generation: u64,
    packages: u64,
    root: Option<String>,
    sources: ConfigSources,
}

impl FoundKey {
    pub(super) fn new(facts: &SessionFacts, sources: ConfigSources) -> Self {
        Self {
            generation: prompt_watch::generation(),
            packages: prompt_watch::package_generation(),
            root: facts.root.clone(),
            sources,
        }
    }
}

/// The skills of a root before the switches, and the package folders.
type Found = (Vec<vis_core::skills::Skill>, SkillView);

pub(super) struct Cache {
    sessions: RefCell<HashMap<String, Entry>>,
    /// The skill lists that sessions with the same root share.
    found: RefCell<Vec<(FoundKey, Found)>>,
    /// The package of each runtime pin that a prompt read selected, by generation.
    pins: RefCell<HashMap<(String, String), KeptPin>>,
    watch: Watch,
    changed: RefCell<Option<mpsc::UnboundedReceiver<()>>>,
    /// Provider counts of whole prompts. A failed count is kept as `None`.
    counts: RefCell<Vec<(CountKey, Option<u64>)>>,
}

impl Default for Cache {
    fn default() -> Self {
        let (kick, changed) = mpsc::unbounded_channel();
        Self {
            sessions: RefCell::default(),
            found: RefCell::default(),
            pins: RefCell::default(),
            watch: Watch::new(kick),
            changed: RefCell::new(Some(changed)),
            counts: RefCell::default(),
        }
    }
}

impl Cache {
    pub(super) fn release(&self, sid: &str) {
        self.sessions.borrow_mut().remove(sid);
    }

    pub(super) fn found(&self, key: &FoundKey) -> Option<Found> {
        self.found
            .borrow()
            .iter()
            .find(|(kept, _)| kept == key)
            .map(|(_, found)| found.clone())
    }

    /// Reuse reviewed package skills when only the nested project list changed.
    pub(super) fn packages(&self, key: &FoundKey) -> Option<Vec<vis_core::skills::PackageDir>> {
        self.found
            .borrow()
            .iter()
            .find(|(old, _)| {
                old.packages == key.packages && old.root == key.root && old.sources == key.sources
            })
            .map(|(_, (_, view))| view.packages.clone())
    }

    pub(super) fn keep_found(&self, key: FoundKey, found: Found) {
        let mut kept = self.found.borrow_mut();
        kept.retain(|(old, _)| {
            old.packages == key.packages && (old.root != key.root || old.sources != key.sources)
        });
        if kept.len() >= ROOTS {
            kept.remove(0);
        }
        kept.push((key, found));
    }

    /// The kept prompt rendered from equal inputs.
    pub(super) fn rendered(&self, sid: &str, inputs: &Rendered) -> Option<Shown> {
        let sessions = self.sessions.borrow();
        let entry = sessions.get(sid)?;
        entry
            .rendered
            .iter()
            .find(|(kept, _)| **kept == *inputs)
            .map(|(_, shown)| shown.clone())
    }

    pub(super) fn keep_rendered(&self, sid: &str, inputs: Rendered, shown: Shown) {
        if let Some(entry) = self.sessions.borrow_mut().get_mut(sid) {
            entry
                .rendered
                .retain(|(kept, _)| kept.query != inputs.query);
            entry.rendered.truncate(3);
            entry.rendered.push((Rc::new(inputs), shown));
        }
    }

    #[expect(
        clippy::option_option,
        reason = "outer: a kept answer; inner: the provider gave no count"
    )]
    pub(super) fn count(&self, key: &CountKey) -> Option<Option<u64>> {
        self.counts
            .borrow()
            .iter()
            .find(|(kept, _)| kept == key)
            .map(|(_, tokens)| *tokens)
    }

    pub(super) fn keep_count(&self, key: CountKey, tokens: Option<u64>) {
        let mut counts = self.counts.borrow_mut();
        counts.retain(|(kept, _)| *kept != key);
        if counts.len() >= COUNTS {
            counts.remove(0);
        }
        counts.push((key, tokens));
    }

    fn slot(&self, facts: &SessionFacts) -> Slot {
        let key = Key::new(facts);
        let mut sessions = self.sessions.borrow_mut();
        if sessions.len() >= SESSIONS && !sessions.contains_key(&facts.session.id) {
            sessions.clear();
        }
        let entry = sessions
            .entry(facts.session.id.clone())
            .or_insert_with(|| Entry {
                facts: facts.clone(),
                used: Instant::now(),
                slots: Vec::new(),
                rendered: Vec::new(),
            });
        entry.used = Instant::now();
        if facts.root == entry.facts.root || entry.slots.is_empty() {
            entry.facts = facts.clone();
        }
        let fresh = |slot: &Slot| {
            slot.get().is_none_or(|base| {
                base.as_ref()
                    .is_some_and(|base| base.expires.is_none_or(|at| Instant::now() < at))
            })
        };
        entry
            .slots
            .retain(|(kept, slot)| kept.generation == key.generation && fresh(slot));
        if let Some((_, slot)) = entry.slots.iter().find(|(kept, _)| *kept == key) {
            return slot.clone();
        }
        if entry.slots.len() >= 2 {
            entry.slots.remove(0);
        }
        let slot = Slot::default();
        entry.slots.push((key, slot.clone()));
        slot
    }
}

impl Installed {
    /// The kept prompt parts of a session. Concurrent callers share one build.
    pub(super) async fn prompt_base(&self, facts: &SessionFacts) -> Result<Rc<Base>, ApiError> {
        let slot = self.prompt_cache.slot(facts);
        let kept = slot
            .get_or_init(|| async { self.build_base(facts).await.ok().map(Rc::new) })
            .await
            .clone();
        let base = if let Some(base) = kept {
            base
        } else {
            // Give the error of a failed build to the caller.
            self.prompt_cache.release(&facts.session.id);
            Rc::new(self.build_base(facts).await?)
        };
        if let Some(view) = &base.skills {
            *self
                .skill_gate(&facts.session.id)
                .write()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = view.clone();
        }
        Ok(base)
    }

    /// The package of a session pin for a prompt read. A read does not start a
    /// worker, so it can use the package that an earlier read selected.
    pub(super) async fn inspected_pin(
        &self,
        id: &str,
        pin: &str,
    ) -> Result<Arc<Package>, ApiError> {
        let generation = prompt_watch::generation();
        let key = (id.to_owned(), pin.to_owned());
        if let Some((kept, package)) = self.prompt_cache.pins.borrow().get(&key)
            && *kept == generation
        {
            return Ok(package.clone());
        }
        // The installed package of the pinned version is the package that a
        // turn selects, unless a migration is configured. Do not check its bytes:
        // the turn checks them before it starts a worker.
        let current = pin
            .split_once('/')
            .filter(|_| super::migration::configured(id, pin).is_none())
            .and_then(|(version, _)| {
                self.package(id)
                    .filter(|p| p.descriptor().version == version && super::can_run(p))
            });
        let package = match current {
            Some(package) => package,
            None => self.select_pin(id, pin).await?.0,
        };
        self.prompt_cache
            .pins
            .borrow_mut()
            .insert(key, (generation, package.clone()));
        Ok(package)
    }

    /// The prompt input of a turn: the kept parts, the extension projects and
    /// the current standing context.
    pub(super) async fn prompt_parts(
        &self,
        facts: &SessionFacts,
        projects: &[PathBuf],
    ) -> Result<(Rc<Base>, prompt::PromptInput, context::Fields), ApiError> {
        let base = self.prompt_base(facts).await?;
        let standing = self
            .store
            .session_context(facts.session.id.clone())
            .await?
            .as_ref()
            .and_then(serde_json::Value::as_object)
            .map(|raw| context::standing_context(&context::session_view(raw)));
        let mut input = base.input.clone();
        if !projects.is_empty()
            && let Some((scope, policy)) = &base.files
        {
            input.extension_projects =
                super::prompt_inspector::guidance_index(scope, policy, projects.iter());
        }
        input.standing_baseline.clone_from(&standing);
        Ok((base, input, standing.unwrap_or_default()))
    }

    async fn build_base(&self, facts: &SessionFacts) -> Result<Base, ApiError> {
        let sources = self.prompt_sources(facts).await?;
        let gateway = self.gateway.borrow().clone();
        let (mut guides, listing, guidance) = tokio::join!(
            BuiltinGuides::read(&gateway, facts),
            self.skill_listing(facts),
            self.prompt_guidance(facts, sources),
        );
        let (listing, skills) = listing.unzip();
        guides.skills = listing.flatten();
        let (input, files) = guidance?;
        let watched = self.watch_inputs(facts, skills.as_ref());
        Ok(Base {
            sources,
            input,
            files,
            guides,
            skills,
            expires: (!watched).then(|| {
                Instant::now()
                    .checked_add(UNWATCHED)
                    .unwrap_or_else(Instant::now)
            }),
        })
    }

    /// Watch the folders that the parts of this session read.
    pub(super) fn watch_inputs(&self, facts: &SessionFacts, skills: Option<&SkillView>) -> bool {
        let Ok((home, user)) = host_roots(&self.home) else {
            return false;
        };
        let mut others = vec![
            home.clone(),
            user.join(".claude"),
            user.join(".pi/agent/skills"),
            user.join(".agents/skills"),
            user.join(".config/opencode"),
        ];
        others.extend(
            std::env::var_os("VIS_EXTENSIONS_DIR")
                .filter(|dir| !dir.is_empty())
                .map(PathBuf::from),
        );
        others.extend(
            skills
                .into_iter()
                .flat_map(|view| &view.packages)
                .map(|dir| PathBuf::from(&dir.dir))
                .filter(|dir| !dir.starts_with(&home)),
        );
        let root = facts.root.as_deref().map(std::path::Path::new);
        prompt_watch::folders(root, &user, others)
            .is_some_and(|folders| self.prompt_cache.watch.ensure(&folders))
    }

    /// Build the parts of the recent sessions again after each change.
    pub(super) fn start_prompt_warmer(self: &Rc<Self>) {
        let Some(changed) = self.prompt_cache.changed.borrow_mut().take() else {
            return;
        };
        let host: Weak<Self> = Rc::downgrade(self);
        crate::server::spawn_local(Box::pin(warm_recent(host.clone())));
        crate::server::spawn_local(Box::pin(rebuild_on_change(host, changed)));
    }

    /// Build the parts of the most recently used sessions again.
    async fn rebuild_recent(&self) {
        let mut recent: Vec<_> = self
            .prompt_cache
            .sessions
            .borrow()
            .values()
            .filter(|entry| entry.used.elapsed() < RECENT)
            .map(|entry| (entry.used, entry.facts.clone()))
            .collect();
        recent.sort_by_key(|row| std::cmp::Reverse(row.0));
        for (_, facts) in recent.into_iter().take(REBUILT) {
            let _ = self.inspect_prompt(facts, Default::default()).await;
        }
    }

    /// Build the prompt parts of a new session and check its runtime package in
    /// the background.
    pub(crate) fn warm_prompt(self: &Rc<Self>, facts: SessionFacts) {
        let host = Rc::downgrade(self);
        crate::server::spawn_local(Box::pin(async move {
            let Some(host) = host.upgrade() else { return };
            let _ = host.prompt_base(&facts).await;
            // The first turn checks the package bytes. Check them now.
            if let Some(pin) = &facts.session.runtime_artifact_digest {
                let _ = host.select_pin(&facts.session.runtime_id, pin).await;
            }
        }));
    }
}

/// After each change, wait for more changes, then build the parts of the
/// recent sessions again.
async fn rebuild_on_change(host: Weak<Installed>, mut changed: mpsc::UnboundedReceiver<()>) {
    while changed.recv().await.is_some() {
        tokio::time::sleep(QUIET).await;
        while changed.try_recv().is_ok() {}
        let Some(host) = host.upgrade() else { return };
        host.rebuild_recent().await;
    }
}

/// Warm recent sessions at startup. Cover distinct roots first.
async fn warm_recent(host: Weak<Installed>) {
    let Some(store) = host.upgrade().map(|host| host.store.clone()) else {
        return;
    };
    for id in store
        .recent_root_sessions(STARTED)
        .await
        .unwrap_or_default()
    {
        let Some(host) = host.upgrade() else { return };
        if let Ok(Some(facts)) = store.session_scope(id).await {
            let _ = host.inspect_prompt(facts, Default::default()).await;
        }
    }
}
