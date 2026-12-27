//! Find the skills of a session and share them with its worker.

use super::*;
use vis_gateway_core::skills::Skill;
use vis_tools::native::{SkillGate, SkillView};

type WeakSkillGate = Weak<std::sync::RwLock<SkillView>>;

#[derive(Default)]
pub(super) struct SkillGates(Lock<BTreeMap<String, WeakSkillGate>>);

impl SkillGates {
    fn current(&self, sid: &str) -> Option<SkillGate> {
        self.0.lock().get(sid)?.upgrade()
    }

    /// A new gate of a member is closed: a block can run before the first
    /// turn sets the view.
    fn for_worker(&self, sid: &str, is_member: bool) -> SkillGate {
        let mut gates = self.0.lock();
        if let Some(gate) = gates.get(sid).and_then(Weak::upgrade) {
            return gate;
        }
        let gate = SkillGate::new(std::sync::RwLock::new(if is_member {
            closed()
        } else {
            SkillView::default()
        }));
        gates.insert(sid.to_owned(), Arc::downgrade(&gate));
        gate
    }

    pub(super) fn sweep(&self) {
        self.0.lock().retain(|_, gate| gate.strong_count() != 0);
    }

    pub(super) fn release(&self, sid: &str) {
        self.0.lock().remove(sid);
    }
}

/// The view of a member: no skill of the host.
fn closed() -> SkillView {
    SkillView {
        global: false,
        project: false,
        ..Default::default()
    }
}

impl Installed {
    /// The skills of a session in their order of precedence, before the
    /// switches, and the package folders that gave them. Sessions with the
    /// same root and sources share them until an input changes.
    pub(crate) async fn skills(
        &self,
        facts: &SessionFacts,
    ) -> Result<(Vec<Skill>, SkillView), ApiError> {
        // Before the cache: it is shared by root and sources, not by owner.
        if facts.is_member() {
            return Ok((Vec::new(), closed()));
        }
        let sources = self.prompt_sources(facts).await?;
        let key = prompt_cache::FoundKey::new(facts, sources);
        if let Some(found) = self.prompt_cache.found(&key) {
            return Ok(found);
        }
        let packages = self.prompt_cache.packages(&key);
        let found = self.read_skills(facts, sources, packages).await?;
        if self.watch_inputs(facts, Some(&found.1)) {
            self.prompt_cache.keep_found(key, found.clone());
        }
        Ok(found)
    }

    async fn read_skills(
        &self,
        facts: &SessionFacts,
        sources: ConfigSources,
        reviewed: Option<Vec<vis_gateway_core::skills::PackageDir>>,
    ) -> Result<(Vec<Skill>, SkillView), ApiError> {
        let root = facts.root.as_deref().map(PathBuf::from);
        let packages = match reviewed {
            Some(known) => known,
            None => {
                crate::host::extensions::package_skills(
                    self.home.clone(),
                    root.clone(),
                    sources,
                    self.packages.clone(),
                )
                .await
            }
        };
        let view = SkillView {
            global: sources.global,
            project: sources.project,
            packages,
            disabled: Default::default(),
        };
        let (_, user) = host_roots(&self.home)
            .map_err(|_| ApiError::new(500, "internal-error", "Cannot read the home folder."))?;
        let found_view = view.clone();
        let skills = crate::host::spawn_blocking(move || {
            vis_tools::native::discover_skills(root.as_deref(), &user, &found_view)
        })
        .await
        .map_err(|_| ApiError::new(500, "internal-error", "Cannot read the skills."))?;
        Ok((skills, view))
    }

    /// The skill view that the worker of a session shares.
    pub(super) fn skill_gate(&self, facts: &SessionFacts) -> SkillGate {
        self.skill_gates
            .for_worker(&facts.session.id, facts.is_member())
    }

    pub(super) fn refresh_skill_gate(&self, sid: &str, view: &SkillView) {
        if let Some(gate) = self.skill_gates.current(sid) {
            *gate
                .write()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = view.clone();
        }
    }

    /// The prompt listing of the skills that the session can use, and the
    /// skill view that the session worker must share.
    pub(super) async fn skill_listing(
        &self,
        facts: &SessionFacts,
    ) -> Option<(Option<String>, SkillView)> {
        let gateway = self.gateway.lock().upgrade()?;
        let (found, mut view) = self.skills(facts).await.ok()?;
        let usable = vis_gateway_core::skills::switched(&gateway, facts, found.clone())
            .await
            .ok()?;
        view.disabled = found
            .iter()
            .filter(|skill| !usable.iter().any(|kept| kept.name == skill.name))
            .map(|skill| skill.name.clone())
            .collect();
        Some((
            vis_gateway_core::skills::listing(&usable, facts.root.as_deref()),
            view,
        ))
    }
}

/// Add the skill listing to the prompt as a built-in extension part.
pub(super) fn add_listing(input: &mut prompt::PromptInput, listing: Option<String>) {
    if let Some(text) = listing {
        input.extensions.push(prompt::Extension {
            name: "foundation-skills".into(),
            alias: None,
            builtin: false,
            common: Some(text),
            leader: None,
            subagent: None,
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn skill_gates_hold_only_live_workers() {
        let gates = SkillGates::default();
        let worker = gates.for_worker("live", false);
        drop(gates.for_worker("gone", false));
        gates.sweep();
        assert_eq!(gates.0.lock().len(), 1);
        assert!(Arc::ptr_eq(&worker, &gates.for_worker("live", false)));
        gates.release("live");
        assert!(gates.0.lock().is_empty());
    }
}
