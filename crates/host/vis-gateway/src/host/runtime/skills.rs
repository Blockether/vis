//! Find the skills of a session and share them with its worker.

use super::*;
use vis_core::skills::Skill;
use vis_tools::native::{SkillGate, SkillView};

impl Installed {
    /// The skills of a session in their order of precedence, before the
    /// switches, and the package folders that gave them. Sessions with the
    /// same root and sources share them until an input changes.
    pub(crate) async fn skills(
        &self,
        facts: &SessionFacts,
    ) -> Result<(Vec<Skill>, SkillView), ApiError> {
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
        reviewed: Option<Vec<vis_core::skills::PackageDir>>,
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
    pub(super) fn skill_gate(&self, sid: &str) -> SkillGate {
        self.skill_gates
            .borrow_mut()
            .entry(sid.to_owned())
            .or_default()
            .clone()
    }

    /// The prompt listing of the skills that the session can use, and the
    /// skill view that the session worker must share.
    pub(super) async fn skill_listing(
        &self,
        facts: &SessionFacts,
    ) -> Option<(Option<String>, SkillView)> {
        let gateway = self.gateway.borrow().upgrade()?;
        let (found, mut view) = self.skills(facts).await.ok()?;
        let usable = vis_core::skills::switched(&gateway, facts, found.clone())
            .await
            .ok()?;
        view.disabled = found
            .iter()
            .filter(|skill| !usable.iter().any(|kept| kept.name == skill.name))
            .map(|skill| skill.name.clone())
            .collect();
        Some((
            vis_core::skills::listing(&usable, facts.root.as_deref()),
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
