//! List and approve reviews without starting a gateway or running source code.

use super::*;
use crate::{host::runtime::interpreter, server::Canonical};
use std::fmt::Write;
use vis_cli::Arguments;
use vis_guest::native::{Package, discover_installed};

fn current(home: &Path, packages: &[Package], identity: &Identity) -> bool {
    packages
        .iter()
        .find(|p| p.descriptor().id == identity.runtime_id)
        .is_some_and(|p| {
            p.digest().is_ok_and(|hash| hash == identity.runtime_digest)
                && interpreter::bind_local(p.clone(), home).is_ok_and(|package| {
                    interpreter::abi(&package) == identity.python_abi
                        && interpreter::bb_version(&package) == identity.bb_version
                })
        })
}

pub(in crate::host::extensions) fn command(
    home: &Path,
    user: &Path,
    op: &str,
    args: &Arguments,
) -> io::Result<String> {
    if op == "approve" {
        if !args.flag("trust") {
            return Err(refuse(
                "Review the source and its requests, then pass --trust.",
            ));
        }
        let pending = reviews(home)?
            .into_iter()
            .find(|row| row.pending() && Some(row.id.as_str()) == args.value("id"));
        let row = pending.ok_or_else(|| {
            refuse("No pending review has this ID. List the current extension requests.")
        })?;
        let packages = discover_installed(home)?;
        let row = row.approve(home, args.flag("direct-network"), || {
            current(home, &packages, &row.identity)
        })?;
        return Ok(format!(
            "Approved access for {}. Vis applies it at the next worker launch.\n",
            row.identity.extension
        ));
    }

    let name = args.value("name");
    if let Some(endpoint) = args.value("direct-network") {
        let name = name
            .ok_or_else(|| refuse("Name the loose extension for this direct network request."))?;
        let source = args
            .value("source")
            .and_then(|path| Path::new(path).canonical().ok());
        let includes_source = args.value("source").is_none();
        let packages = discover_installed(home)?;
        let mut matches = reviews(home)?.into_iter().filter(|row| {
            row.identity.extension == name
                && (includes_source || source.as_ref() == Some(&row.identity.path))
                && row.identity.source_current()
                && current(home, &packages, &row.identity)
        });
        let row = matches
            .next()
            .ok_or_else(|| refuse("No current loose extension matches. Load it and try again."))?;
        if matches.next().is_some() {
            return Err(refuse(
                "More than one loose file matches. Use --source to select the file.",
            ));
        }
        let request = row.identity.checked(user, home, "network", endpoint)?;
        row.identity.record(home, [request])?;
    }

    let rows = reviews(home)?
        .into_iter()
        .filter(|row| row.pending() && name.is_none_or(|name| row.identity.extension == name));
    Ok(list(rows))
}

fn list(rows: impl IntoIterator<Item = Review>) -> String {
    let mut out = String::new();
    for row in rows {
        let item = &row.identity;
        let _ = writeln!(out, "{} — {}", item.extension, item.path.display());
        let _ = writeln!(out, "  Source SHA-256: {}", item.source_digest);
        let _ = writeln!(
            out,
            "  Runtime: {} — {}",
            item.runtime_id, item.runtime_digest
        );
        let mut direct = "";
        for (kind, request) in row.requests {
            match kind.as_str() {
                "network" => {
                    direct = " --direct-network";
                    let _ = writeln!(
                        out,
                        "  Direct network to all hosts (requested for {request})"
                    );
                }
                "proxy" => {
                    let _ = writeln!(out, "  Network through the proxy to {request}");
                }
                _ => {
                    let _ = writeln!(out, "  {kind} {request}");
                }
            }
        }
        let _ = writeln!(out, "  vis extension approve {} --trust{direct}", row.id);
    }
    if out.is_empty() {
        out.push_str("No pending extension access requests.\n");
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn displays_direct_scope_and_requires_explicit_trust() {
        let row = Review {
            identity: Identity {
                path: "/test/greet.toy".into(),
                extension: "greeting".into(),
                source_digest: "source".into(),
                runtime_id: "toy-extension".into(),
                runtime_digest: "runtime".into(),
                python_abi: None,
                bb_version: None,
            },
            id: "review-id".into(),
            requests: [("network".into(), "example.test:22".into())].into(),
            approval: None,
        };
        assert_eq!(
            list([row]),
            "greeting — /test/greet.toy\n  Source SHA-256: source\n  Runtime: toy-extension — runtime\n  Direct network to all hosts (requested for example.test:22)\n  vis extension approve review-id --trust --direct-network\n"
        );
        let args = Arguments::default();
        assert_eq!(
            command(Path::new("/absent"), Path::new("/absent"), "approve", &args)
                .unwrap_err()
                .to_string(),
            "Review the source and its requests, then pass --trust."
        );
    }
}
