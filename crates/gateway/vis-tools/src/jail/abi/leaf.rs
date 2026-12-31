//! Mandatory isolation for Direct and identity workers. Never accept a session
//! profile, caller-built command, terminal or optional sandbox setting here.
use super::{Jail, LaunchPolicy, Started, invalid};
use std::{io, path::Path, process::Command};

impl Jail {
    pub(in crate::jail) fn spawn_isolated<G>(
        &self,
        entry: &Path,
        run: &Path,
        #[cfg(target_os = "macos")] owner: &std::ffi::CStr,
        authorize: impl FnOnce() -> io::Result<G>,
    ) -> io::Result<Started> {
        if entry.canonicalize()? != entry
            || run.canonicalize()? != run
            || entry.starts_with(run)
            || !entry.is_file()
            || !run.is_dir()
            || run.read_dir()?.next().is_some()
        {
            return Err(invalid(
                "Expected a separate entry and empty scratch directory",
            ));
        }
        #[cfg(target_os = "linux")]
        let policy = crate::jail::linux::leaf(entry, run)?;
        #[cfg(target_os = "macos")]
        let policy = LaunchPolicy {
            confined: true,
            explicit_env: true,
            profile: Some(crate::jail::macos::seatbelt::leaf(entry, run, owner)?),
            ..LaunchPolicy::default()
        };
        let mut command = Command::new(entry);
        command.env_clear().current_dir(run);
        validate(&policy)?;
        self.spawn_checked(&command, &policy, false, authorize)
    }
}

// Only the fixed backend builders above produce the platform-specific payload.
// Reject extra ABI grants even if a builder gains new defaults in the future.
fn validate(policy: &LaunchPolicy) -> io::Result<()> {
    #[cfg(target_os = "linux")]
    let isolated = matches!(policy.mode, super::LaunchMode::Leaf)
        && policy.profile.is_none()
        && !policy.prefix.is_empty();
    #[cfg(target_os = "macos")]
    let isolated = policy.prefix.is_empty()
        && policy
            .profile
            .as_ref()
            .is_some_and(|p| !p.as_bytes().is_empty());
    if !isolated
        || !policy.confined
        || !policy.explicit_env
        || policy.proxy_port != 0
        || policy.inbound_port != 0
        || !policy.ops.is_empty()
        || !policy.fds.is_empty()
    {
        return Err(invalid("Expected an isolated worker without extra grants"));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_policy::{LaunchOp, PassFd, Profile};

    // Synthetic payloads test the ABI envelope only. The real worker tests
    // exercise the platform compilers and the pinned native backend.
    fn envelope() -> LaunchPolicy {
        LaunchPolicy {
            confined: true,
            explicit_env: true,
            #[cfg(target_os = "linux")]
            mode: super::super::LaunchMode::Leaf,
            #[cfg(target_os = "linux")]
            prefix: vec!["visjail".into()],
            #[cfg(target_os = "macos")]
            profile: Some(c"(deny default)".to_owned()),
            ..LaunchPolicy::default()
        }
    }

    #[test]
    fn no_downgrade_or_extra_authority() {
        validate(&envelope()).unwrap();
        let cases: &[fn(&mut LaunchPolicy)] = &[
            |p| p.confined = false,
            |p| p.explicit_env = false,
            |p| p.proxy_port = 1,
            |p| p.inbound_port = 1,
            #[cfg(target_os = "macos")]
            |p| p.profile = None,
            #[cfg(target_os = "macos")]
            |p| p.prefix.push("sh".into()),
            #[cfg(target_os = "linux")]
            |p| p.mode = super::super::LaunchMode::Namespace,
            #[cfg(target_os = "linux")]
            |p| p.prefix.clear(),
        ];
        for change in cases {
            let mut policy = envelope();
            change(&mut policy);
            assert!(validate(&policy).is_err());
        }
        for profile in [
            Profile {
                pass_fds: vec![PassFd {
                    source: 9,
                    target: 3,
                }],
                ..Profile::default()
            },
            Profile {
                launch_ops: vec![LaunchOp::SetPgid],
                ..Profile::default()
            },
        ] {
            assert!(validate(&envelope().with_launch(&profile).unwrap()).is_err());
        }
    }
}
