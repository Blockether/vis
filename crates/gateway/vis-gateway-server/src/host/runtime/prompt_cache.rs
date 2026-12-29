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
    collections::HashMap,
    path::PathBuf,
    sync::{Arc, Weak},
    time::{Duration, Instant},
};
use tokio::sync::{OnceCell, mpsc};
use vis_codec::lock::Lock;
use vis_config::ConfigSources;
use vis_contract::context::SessionContext;
use vis_engine::prompt;
use vis_gateway_core::{
    ApiError,
    services::PromptOptions,
    store::{SessionFacts, Store},
};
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
    channel: String,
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
            channel: s.channel.clone(),
            project: s.project_id.clone(),
            version: s.version,
        }
    }
}

type Slot = Arc<OnceCell<Option<Arc<Base>>>>;

struct Entry {
    facts: SessionFacts,
    used: Instant,
    /// At most two parts: the session root and the root of a nested project turn.
    slots: Vec<(Key, Slot)>,
    /// The last rendered prompt of each set of options.
    rendered: Vec<(Arc<Rendered>, Shown)>,
}

/// A rendered prompt: the JSON bytes with byte estimates and the whole text.
#[derive(Clone)]
pub(super) struct Shown {
    pub(super) bytes: Arc<[u8]>,
    pub(super) whole: Arc<str>,
}

/// The provider, the model and a hash of the whole prompt text.
pub(super) type CountKey = (String, String, u64);
const COUNTS: usize = 16;

/// The inputs of a rendered prompt. Equal inputs give equal bytes.
#[derive(PartialEq)]
pub(super) struct Rendered {
    pub(super) options: PromptOptions,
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
type Found = (Vec<vis_gateway_core::skills::Skill>, SkillView);

pub(super) struct Cache {
    sessions: Lock<HashMap<String, Entry>>,
    /// The skill lists that sessions with the same root share.
    found: Lock<Vec<(FoundKey, Found)>>,
    watch: Watch,
    changed: Lock<Option<mpsc::UnboundedReceiver<()>>>,
    /// Provider counts of whole prompts. A failed count is kept as `None`.
    counts: Lock<Vec<(CountKey, Option<u64>)>>,
}

impl Default for Cache {
    fn default() -> Self {
        let (kick, changed) = mpsc::unbounded_channel();
        Self {
            sessions: Lock::default(),
            found: Lock::default(),
            watch: Watch::new(kick),
            changed: Lock::new(Some(changed)),
            counts: Lock::default(),
        }
    }
}

impl Cache {
    pub(super) fn release(&self, sid: &str) {
        self.sessions.lock().remove(sid);
    }

    pub(super) fn reload_session(&self, facts: &SessionFacts, sources: ConfigSources) {
        self.release(&facts.session.id);
        // Repeat discovery on the next read. Keep other sessions' rendered prompts.
        let key = FoundKey::new(facts, sources);
        self.found
            .lock()
            .retain(|(old, _)| old.root != key.root || old.sources != key.sources);
    }

    pub(super) fn found(&self, key: &FoundKey) -> Option<Found> {
        self.found
            .lock()
            .iter()
            .find(|(kept, _)| kept == key)
            .map(|(_, found)| found.clone())
    }

    /// Reuse reviewed package skills when only the nested project list changed.
    pub(super) fn packages(
        &self,
        key: &FoundKey,
    ) -> Option<Vec<vis_gateway_core::skills::PackageDir>> {
        self.found
            .lock()
            .iter()
            .find(|(old, _)| {
                old.packages == key.packages && old.root == key.root && old.sources == key.sources
            })
            .map(|(_, (_, view))| view.packages.clone())
    }

    pub(super) fn keep_found(&self, key: FoundKey, found: Found) {
        let mut kept = self.found.lock();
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
        let sessions = self.sessions.lock();
        let entry = sessions.get(sid)?;
        entry
            .rendered
            .iter()
            .find(|(kept, _)| **kept == *inputs)
            .map(|(_, shown)| shown.clone())
    }

    pub(super) fn keep_rendered(&self, sid: &str, inputs: Rendered, shown: Shown) {
        if let Some(entry) = self.sessions.lock().get_mut(sid) {
            entry
                .rendered
                .retain(|(kept, _)| kept.options != inputs.options);
            entry.rendered.truncate(3);
            entry.rendered.push((Arc::new(inputs), shown));
        }
    }

    #[expect(
        clippy::option_option,
        reason = "outer: a kept answer; inner: the provider gave no count"
    )]
    pub(super) fn count(&self, key: &CountKey) -> Option<Option<u64>> {
        self.counts
            .lock()
            .iter()
            .find(|(kept, _)| kept == key)
            .map(|(_, tokens)| *tokens)
    }

    pub(super) fn keep_count(&self, key: CountKey, tokens: Option<u64>) {
        let mut counts = self.counts.lock();
        counts.retain(|(kept, _)| *kept != key);
        if counts.len() >= COUNTS {
            counts.remove(0);
        }
        counts.push((key, tokens));
    }

    fn slot(&self, facts: &SessionFacts) -> Slot {
        let key = Key::new(facts);
        let mut sessions = self.sessions.lock();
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
    pub(super) async fn prompt_base(&self, facts: &SessionFacts) -> Result<Arc<Base>, ApiError> {
        let slot = self.prompt_cache.slot(facts);
        let kept = slot
            .get_or_init(|| async { self.build_base(facts).await.ok().map(Arc::new) })
            .await
            .clone();
        let base = if let Some(base) = kept {
            base
        } else {
            // Give the error of a failed build to the caller.
            self.prompt_cache.release(&facts.session.id);
            Arc::new(self.build_base(facts).await?)
        };
        if let Some(view) = &base.skills {
            self.refresh_skill_gate(&facts.session.id, view);
        }
        Ok(base)
    }

    /// The prompt input of a turn: the kept parts, the extension projects and
    /// the current standing context.
    pub(super) async fn prompt_parts(
        &self,
        facts: &SessionFacts,
        projects: &[PathBuf],
    ) -> Result<(Arc<Base>, prompt::PromptInput, Option<SessionContext>), ApiError> {
        let base = self.prompt_base(facts).await?;
        let snapshot = self.store.session_context(facts.session.id.clone()).await?;
        // The host does not look into the folder of a member.
        let own_root = facts.root.as_deref().filter(|_| !facts.is_member());
        let standing = standing(snapshot, own_root).await;
        let mut input = base.input.clone();
        if !projects.is_empty()
            && let Some((scope, policy)) = &base.files
        {
            input.extension_projects =
                super::prompt_inspector::guidance_index(scope, policy, projects.iter());
        }
        Ok((base, input, standing))
    }

    async fn build_base(&self, facts: &SessionFacts) -> Result<Base, ApiError> {
        let sources = self.prompt_sources(facts).await?;
        let gateway = self.gateway.lock().clone();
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
        let Some((_, global)) = crate::host::extensions::layers(&home, &user, None).next() else {
            return false;
        };
        if !global.starts_with(&home) {
            others.push(global.clone());
        }
        others.extend(
            skills
                .into_iter()
                .flat_map(|view| &view.packages)
                .map(|dir| PathBuf::from(&dir.dir))
                .filter(|dir| !dir.starts_with(&home)),
        );
        // The host does not look into the folder of a member.
        let root = facts.root.as_deref().filter(|_| !facts.is_member());
        let root = root.map(std::path::Path::new);
        prompt_watch::folders(root, &user, others)
            .is_some_and(|folders| self.prompt_cache.watch.ensure(&folders, &global))
    }

    /// Build the parts of the recent sessions again after each change.
    pub(super) fn start_prompt_warmer(self: &Arc<Self>) {
        let Some(changed) = self.prompt_cache.changed.lock().take() else {
            return;
        };
        let host: Weak<Self> = Arc::downgrade(self);
        crate::server::spawn(Box::pin(warm_recent(host.clone())));
        crate::server::spawn(Box::pin(rebuild_on_change(host, changed)));
    }

    /// Build the parts of the most recently used sessions again.
    async fn rebuild_recent(&self) {
        let mut recent: Vec<_> = self
            .prompt_cache
            .sessions
            .lock()
            .values()
            .filter(|entry| entry.used.elapsed() < RECENT)
            .map(|entry| (entry.used, entry.facts.clone()))
            .collect();
        recent.sort_by_key(|row| std::cmp::Reverse(row.0));
        for (_, facts) in recent.into_iter().take(REBUILT) {
            let _ = self.inspect_prompt(facts, Default::default()).await;
        }
    }

    /// Build the prompt parts of a new session in the background.
    pub(crate) fn warm_prompt(self: &Arc<Self>, facts: SessionFacts) {
        let host = Arc::downgrade(self);
        crate::server::spawn(Box::pin(async move {
            let Some(host) = host.upgrade() else { return };
            let _ = host.prompt_base(&facts).await;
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
    vis_contract::env::login::ready().await;
    let Some(store) = host.upgrade().map(|host| host.store.clone()) else {
        return;
    };
    for id in store
        .recent_root_sessions(STARTED)
        .await
        .unwrap_or_default()
    {
        let Some(host) = host.upgrade() else { return };
        if let Ok(Some(facts)) = store.session_get(id).await {
            let _ = host.inspect_prompt(facts, Default::default()).await;
        }
    }
}

/// The session as the prompt shows it. The first tool publishes the facts about the computer
/// and the project. The prompt has them before that, so its start does not change.
async fn standing(snapshot: Option<SessionContext>, root: Option<&str>) -> Option<SessionContext> {
    let mut session = snapshot?;
    if session.session_env.is_none() {
        let env = super::session_facts::environment(root.map(PathBuf::from)).await;
        session.session_env = Some(env);
    }
    Some(session)
}

#[tokio::test]
async fn first_prompt_has_the_same_host_and_project_as_after_a_tool() {
    use vis_contract::context::ProjectKind;
    use vis_gateway_core::store::context::{Facts, snapshot};

    let root = std::env::temp_dir().join(format!("vis-prompt-env-{}", std::process::id()));
    std::fs::create_dir_all(&root).unwrap();
    let before = snapshot(Facts {
        sid: "s",
        channel: "web",
        root: root.to_str(),
        parent: None,
        scope: (1, 1),
        goal: None,
    });
    let mut after = before.clone();
    after.session_env = Some(super::session_facts::environment(Some(root.clone())).await);
    let first = standing(Some(before), root.to_str()).await.unwrap();
    let next = standing(Some(after), root.to_str()).await.unwrap();
    std::fs::remove_dir(&root).unwrap();
    assert_eq!(first, next);
    let env = first.session_env.as_ref().unwrap();
    assert_eq!(env.host.os, std::env::consts::OS);
    assert_eq!(env.project.as_ref().unwrap().kind, ProjectKind::Single);
    let line = vis_engine::context::session_snapshot(&first, None).unwrap();
    assert!(
        line.starts_with("Context: ") && line.ends_with(" · single"),
        "{line}"
    );
}
