//! Call the owner of an installed setting with its reviewed package.

use super::*;
use crate::host::extensions::loose_review::worker::seed_review;
use vis_config::SettingSpec;
use vis_gateway_core::{
    ApiError,
    services::{HostSettings, SettingTarget},
};

struct Owner {
    runtime: Arc<Package>,
    snapshot: Snapshot,
    specs: Vec<SettingSpec>,
    worker_settings: Object,
}

#[derive(Default)]
pub(in crate::host) struct Catalog {
    owners: Vec<Owner>,
    issues: Vec<SettingIssue>,
    user: PathBuf,
}

impl Catalog {
    pub(in crate::host) async fn scan(
        home: PathBuf,
        root: Option<PathBuf>,
        sources: ConfigSources,
        runtimes: Vec<Arc<Package>>,
        resources: &Path,
    ) -> Self {
        let Ok((reviewed, user)) =
            scan_reviewed(home.clone(), root.clone(), sources, runtimes, true).await
        else {
            return Self::default();
        };
        let mut owners = Vec::<Owner>::new();
        let mut issues = Vec::<SettingIssue>::new();
        for Reviewed { runtime, packages } in reviewed {
            let Ok(mut review) = packages else {
                continue;
            };
            issues.extend(review.issues);
            let worker_settings =
                hello_settings(&home, root.as_deref(), sources, &runtime.descriptor().id).await;
            if let Ok((rows, _)) =
                loose::pick(&home, &user, root.as_deref(), sources, &runtime, resources).await
            {
                let mut selected: Vec<_> = rows
                    .into_iter()
                    .filter(|row| {
                        if review
                            .snapshots
                            .iter()
                            .any(|manifest| manifest.name() == row.name())
                        {
                            return false;
                        }
                        row.loose_review.as_ref().is_some_and(|(home, identity)| {
                            seed_review(identity, home, &user, &row.declaration).is_ok()
                        })
                    })
                    .collect();
                review.snapshots.append(&mut selected);
            }
            for snapshot in review.snapshots {
                let position =
                    owners.binary_search_by(|row| row.snapshot.name().cmp(snapshot.name()));
                if !snapshot.project
                    && position.is_ok_and(|index| {
                        owners.get(index).is_some_and(|row| row.snapshot.project)
                    })
                {
                    continue;
                }
                let specs =
                    services::settings::declarations(&snapshot.declaration, snapshot.project);
                let owner = Owner {
                    runtime: runtime.clone(),
                    snapshot,
                    specs,
                    worker_settings: worker_settings.clone(),
                };
                match position {
                    Ok(index) => {
                        if let Some(row) = owners.get_mut(index) {
                            *row = owner;
                        }
                    }
                    Err(index) => owners.insert(index, owner),
                }
            }
        }
        issues.retain(|issue| {
            owners
                .binary_search_by(|row| row.snapshot.name().cmp(&issue.name))
                .is_err()
        });
        // If no approved owner survived, report the preferred installed scope.
        issues.sort_by(|a, b| a.name.cmp(&b.name).then_with(|| b.project.cmp(&a.project)));
        issues.dedup_by(|a, b| a.name == b.name);
        Self {
            owners,
            issues,
            user,
        }
    }

    pub(in crate::host) async fn read(
        self,
        resources: &Path,
        host: &HostContext,
        target: SettingTarget<'_>,
    ) -> HostSettings {
        let mut result = HostSettings {
            sections: self
                .owners
                .iter()
                .map(|owner| {
                    let mut row = section(
                        owner.snapshot.name(),
                        &owner.snapshot.installed,
                        owner.snapshot.project,
                        &self.user,
                        target.root,
                        None,
                    );
                    if let Some((home, identity)) = &owner.snapshot.loose_review
                        && let Some(review) =
                            identity.receipt(home).filter(|review| review.pending())
                    {
                        row["access_review"] =
                            json!({"id":review.id,"count":review.requests.len()});
                    }
                    row
                })
                .chain(self.issues.iter().map(|issue| {
                    section(
                        &issue.name,
                        &issue.path,
                        issue.project,
                        &self.user,
                        target.root,
                        Some(issue.stale),
                    )
                }))
                .collect(),
            ..HostSettings::default()
        };
        let mut claimed: BTreeSet<_> = vis_config::settings::builtins()
            .iter()
            .map(|spec| spec.id.clone())
            .collect();
        let packages = self
            .owners
            .iter()
            .flat_map(|owner| owner.snapshot.skill_dirs())
            .collect();
        let (skills, sources) = skill_specs(&self.user, target, packages).await;
        result.skill_sources = sources;
        result.specs.extend(
            skills
                .into_iter()
                .filter(|spec| claimed.insert(spec.id.clone())),
        );
        let mut owners = self.owners;
        owners.sort_by_key(|owner| owner.snapshot.project);
        for owner in owners.into_iter().rev() {
            let count = result.specs.len();
            result.specs.extend(
                owner
                    .specs
                    .iter()
                    .filter(|s| claimed.insert(s.id.clone()))
                    .cloned(),
            );
            for spec in tail(&result.specs, count) {
                if has_handler(&owner.snapshot.declaration, &spec.id, "on_change") {
                    result.change_hooks.insert(spec.id.clone());
                }
            }
            let Some(root) = target.root.filter(|_| target.sources.project) else {
                continue;
            };
            if !tail(&result.specs, count)
                .iter()
                .any(|spec| spec.is_external)
            {
                continue;
            }
            if let Ok((worker, bound)) = owner
                .bind(resources, self.user.clone(), host, target.sources)
                .await
            {
                for spec in tail(&result.specs, count)
                    .iter()
                    .filter(|spec| spec.is_external)
                {
                    let args = Object::from_iter([("root".into(), json!(root))]);
                    if let Ok(value) = request(&worker, &bound, spec, "read", args).await
                        && !value.is_null()
                        && let Some(value) = spec.coerce(&value)
                    {
                        result.external.insert(spec.id.clone(), value);
                    }
                }
            }
        }
        result
    }

    pub(in crate::host) async fn dispatch(
        mut self,
        resources: &Path,
        host: &HostContext,
        target: SettingTarget<'_>,
        spec: &SettingSpec,
        slot: &str,
        args: Object,
    ) -> Result<(), ApiError> {
        let index = self
            .owners
            .binary_search_by(|row| row.snapshot.name().cmp(&spec.owner))
            .map_err(|_| unavailable())?;
        let owner = self.owners.swap_remove(index);
        if !owner.specs.contains(spec) {
            return Err(unavailable());
        }
        if !has_handler(&owner.snapshot.declaration, &spec.id, slot) {
            return if slot == "on_change" {
                Ok(())
            } else {
                Err(unavailable())
            };
        }
        let (worker, bound) = owner
            .bind(resources, self.user, host, target.sources)
            .await?;
        request(&worker, &bound, spec, slot, args).await.map(|_| ())
    }
}

/// The switch of each skill of the target. The global scope has no project
/// skills.
async fn skill_specs(
    user: &Path,
    target: SettingTarget<'_>,
    packages: Vec<vis_gateway_core::skills::PackageDir>,
) -> (Vec<SettingSpec>, std::collections::BTreeMap<String, String>) {
    let root = target
        .root
        .filter(|_| target.scope != "global")
        .map(PathBuf::from);
    let view = vis_tools::native::SkillView {
        // An unread home has no user skills.
        global: target.sources.global && !user.as_os_str().is_empty(),
        project: target.sources.project,
        packages,
        disabled: Default::default(),
    };
    let user = user.to_owned();
    crate::host::spawn_blocking(move || {
        use vis_gateway_core::skills::{Source, setting_spec};
        let mut sources = std::collections::BTreeMap::new();
        let mut specs = Vec::new();
        for skill in vis_tools::native::discover_skills(root.as_deref(), &user, &view) {
            let Some(spec) = setting_spec(&skill) else {
                continue;
            };
            match skill.source {
                Source::Package => (),
                Source::Project => {
                    sources.insert(spec.id.clone(), "Project".into());
                }
                Source::Global => {
                    let dir = Path::new(&skill.dir);
                    let resolved = dir.canonicalize().unwrap_or_else(|_| dir.to_owned());
                    sources.insert(spec.id.clone(), skill_source(&resolved).into());
                }
            }
            specs.push(spec);
        }
        (specs, sources)
    })
    .await
    .unwrap_or_default()
}

// Use the installation behind a link, never a prefix of the skill name.
fn skill_source(dir: &Path) -> &str {
    let Some(parent) = dir.parent().and_then(Path::parent) else {
        return "Global";
    };
    let name = parent
        .file_name()
        .and_then(|part| part.to_str())
        .unwrap_or_default();
    match name.trim_start_matches('.') {
        "" | "agents" | "claude" | "pi" | "opencode" => "Global",
        provider => provider,
    }
}

#[test]
fn skill_source_uses_the_installation_not_the_skill_name() {
    assert_eq!(
        skill_source(Path::new("/home/.bailian/skills/web")),
        "bailian"
    );
    assert_eq!(
        skill_source(Path::new("/home/.agents/skills/bailian-cli")),
        "Global"
    );
}

fn has_handler(declaration: &Value, id: &str, slot: &str) -> bool {
    items(&declaration["settings"]).any(|row| row["id"] == id && row[slot].is_string())
}

fn section(
    name: &str,
    path: &Path,
    project: bool,
    user: &Path,
    root: Option<&str>,
    issue: Option<bool>,
) -> Value {
    let path = if let Some(local) = root.and_then(|root| path.strip_prefix(root).ok()) {
        local.to_string_lossy()
    } else if let Ok(local) = path.strip_prefix(user) {
        format!("~/{}", local.display()).into()
    } else {
        path.to_string_lossy()
    };
    let mut row = json!({"name":name,"origin":if project { "project" } else { "global" },
                        "path":path,"status":"loaded"});
    if let Some(stale) = issue {
        row["status"] = json!(if stale { "stale" } else { "failed" });
        row["error"] = json!(if stale {
            "The package changed after review."
        } else {
            "The package could not pass review checks."
        });
    }
    row
}

impl Owner {
    async fn bind(
        self,
        resources: &Path,
        user: PathBuf,
        host: &HostContext,
        sources: ConfigSources,
    ) -> Result<(Worker, Bound), ApiError> {
        start(
            self.runtime,
            resources,
            user,
            self.snapshot,
            host,
            StartOptions {
                specs: self.specs,
                sources,
                nested: None,
                automation_input: None,
                activity: None,
                worker_settings: self.worker_settings,
            },
        )
        .await
        .map(|(worker, bound, _)| (worker, bound))
        .map_err(|_| unavailable())
    }
}

pub(in crate::host) fn unavailable() -> ApiError {
    ApiError::new(
        503,
        "setting-unavailable",
        "The setting owner is not available",
    )
}

async fn request(
    worker: &Worker,
    bound: &Bound,
    spec: &SettingSpec,
    slot: &str,
    arguments: Object,
) -> Result<Value, ApiError> {
    let target = format!("settings/{}/{slot}", spec.id);
    if !bound.bound.contains(&target) {
        return Err(unavailable());
    }
    let call = crate::server::NativeRandom
        .uuid()
        .map(CallId)
        .ok_or_else(unavailable)?;
    tokio::time::timeout(
        Duration::from_secs(10),
        worker.peer.request(Frame::Call(Call {
            package: None,
            call,
            target,
            kind: CallKind::Callback,
            arguments,
            context: Object::new(),
        })),
    )
    .await
    .map_err(|_| ApiError::new(408, "setting-timeout", "The setting callback timed out"))?
    .map_err(|error| {
        ApiError::new(
            409,
            "setting-failed",
            if spec.is_secret {
                "The setting callback failed".to_owned()
            } else {
                error.message
            },
        )
    })
}

/// The items from `from` on; empty when `from` is past the end.
fn tail<T>(items: &[T], from: usize) -> &[T] {
    items.get(from..).unwrap_or_default()
}
