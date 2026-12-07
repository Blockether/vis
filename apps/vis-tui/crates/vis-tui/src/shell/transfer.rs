//! Read and write session transfer files off the shell input path.

use std::path::PathBuf;

use vis_tui_wire::{
    Client,
    navigator::{ExportFormat, Query},
};

use crate::{
    agent_team::notifications::{Level, NamedLink, Notice},
    navigator::menu::ImportPlace,
};

use super::palette_action::Reply;

pub struct Imported {
    pub(super) id: String,
    pub(super) project: Option<String>,
    pub(super) notice: Notice,
}

pub(super) async fn export(
    client: &Client,
    session: &str,
    format: ExportFormat,
    name: String,
) -> Result<Notice, String> {
    let data = client
        .navigator_export(session, format)
        .await
        .map_err(|error| error.to_string())?;
    tokio::task::spawn_blocking(move || {
        let home = std::env::home_dir().ok_or_else(|| "Home directory not found".to_owned())?;
        let config = std::env::var_os("XDG_CONFIG_HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| home.join(".config"));
        let dirs = std::fs::read_to_string(config.join("user-dirs.dirs")).ok();
        let dir = super::paths::downloads_dir(&home, dirs.as_deref()).join("Vis Artifacts");
        let path = crate::navigator::transfer::write_export(&dir, &name, &data)
            .map_err(|error| error.to_string())?;
        let folder = super::paths::abbreviate_home(&dir.to_string_lossy(), &home).into_owned();
        let label = crate::navigator::transfer::FORMATS
            .iter()
            .find(|row| row.id == format)
            .map_or("file", |row| row.label);
        Ok(Notice {
            text: format!("{folder}\n{name}"),
            title: Some(format!("Exported as {label}")),
            level: Level::Success,
            ttl_ms: Some(10_000),
            links: [folder, name]
                .into_iter()
                .map(|text| NamedLink {
                    text,
                    path: path.to_string_lossy().into_owned(),
                })
                .collect(),
            ..Notice::default()
        })
    })
    .await
    .map_err(|error| error.to_string())?
}

pub(super) async fn import(client: &Client, typed: String, mut place: ImportPlace) -> Reply {
    let home = std::env::home_dir();
    let candidate = typed.clone();
    let file = tokio::task::spawn_blocking(move || {
        crate::navigator::transfer::import_file(&candidate, home.as_deref())
    })
    .await
    .ok()
    .flatten();
    let Some(file) = file else {
        return Reply::Import(Err(Notice {
            text: format!("No readable file at {}", typed.trim()),
            level: Level::Warn,
            ttl_ms: Some(Level::Warn.ttl()),
            ..Notice::default()
        }));
    };
    if place.choose {
        if let Some(project) = &place.project {
            let groups = client
                .navigator_query(&Query::Groups {
                    project: project.clone(),
                    archived: false,
                    limit: None,
                    offset: 0,
                })
                .await
                .unwrap_or_default();
            if let Some(groups) = groups["groups"].as_array().filter(|g| !g.is_empty()) {
                return Reply::ImportGroups {
                    path: typed,
                    place,
                    groups: groups.clone(),
                };
            }
        }
        place.group = None;
    }
    let result = import_file(client, file, place).await;
    Reply::Import(result.map_err(|error| Notice {
        text: format!("Could not import the session: {error}"),
        level: Level::Error,
        ttl_ms: Some(Level::Error.ttl()),
        ..Notice::default()
    }))
}

async fn import_file(
    client: &Client,
    path: PathBuf,
    place: ImportPlace,
) -> Result<Imported, String> {
    use vis_tui_wire::navigator::Mutation;

    let file = tokio::fs::File::open(&path)
        .await
        .map_err(|error| error.to_string())?;
    let group = place.group.as_deref();
    let root = (!place.root.is_empty() && group.is_none()).then_some(place.root.as_str());
    let soul = client
        .navigator_import(root, group, None, file)
        .await
        .map_err(|error| error.to_string())?;
    let id = soul["id"]
        .as_str()
        .filter(|id| !id.is_empty())
        .ok_or("Gateway did not return the session ID")?
        .to_owned();
    if let Some(project) = place.project.as_deref().filter(|_| group.is_none()) {
        client
            .navigator_mutation(&Mutation::EditSession {
                id: id.clone(),
                edit: serde_json::json!({"project_id": project}),
            })
            .await
            .map_err(|error| error.to_string())?;
    }
    let title = soul["title"]
        .as_str()
        .filter(|s| !s.is_empty())
        .or_else(|| path.file_name()?.to_str())
        .unwrap_or_default();
    let location = if group.is_some() {
        place
            .group_name
            .as_deref()
            .or_else(|| soul["group_name"].as_str())
            .map_or_else(
                || "In the selected group".into(),
                |name| format!("In the group {name}"),
            )
    } else {
        "In the sessions of the project".into()
    };
    let project = place
        .project
        .or_else(|| soul["project_id"].as_str().map(str::to_owned));
    Ok(Imported {
        id,
        project,
        notice: Notice {
            text: format!("{title}\n{location}"),
            title: Some("Imported session".into()),
            level: Level::Success,
            ttl_ms: Some(10_000),
            ..Notice::default()
        },
    })
}
