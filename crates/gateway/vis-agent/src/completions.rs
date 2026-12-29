//! Install the shell completion scripts of `vis-agent`, and remove them again.
//!
//! - bash: `$XDG_DATA_HOME/bash-completion/completions/vis-agent`, which
//!   bash-completion loads when it is needed.
//! - zsh: `~/.zfunc/_vis-agent` and a marked `fpath` block in `.zshrc`. The
//!   folder belongs to the user, so no system folder changes.
//! - fish: `$XDG_CONFIG_HOME/fish/completions/vis-agent.fish`.
//! - PowerShell (Windows): a script in `$VIS_HOME/completion` and a marked
//!   block in each PowerShell profile that loads it.
use crate::{
    paths::{Env, user_home},
    ui::Ctx,
};
use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_contract::env::Var;
use vis_gateway_server::vis_cli::completion::{Shell, script};

const PROGRAM: &str = "vis-agent";
pub(crate) const BEGIN: &str = "# >>> Vis Agent completion >>>";
pub(crate) const END: &str = "# <<< Vis Agent completion <<<";

/// A completion file and its shell.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Target {
    pub(crate) shell: Shell,
    pub(crate) file: PathBuf,
}

fn xdg(env: &Env, var: Var, home: &Path, default: &str) -> PathBuf {
    env.get(var)
        .map_or_else(|| home.join(default), PathBuf::from)
}

fn zdotdir(env: &Env, home: &Path) -> PathBuf {
    env.get(Var::ZshFolder)
        .map_or_else(|| home.to_owned(), PathBuf::from)
}

fn on_path(env: &Env, program: &str) -> bool {
    env.get(Var::Path)
        .is_some_and(|path| std::env::split_paths(&path).any(|dir| dir.join(program).is_file()))
}

fn has_zsh(env: &Env) -> bool {
    env.text(Var::Shell).is_some_and(|s| s.ends_with("/zsh"))
        || Path::new("/bin/zsh").is_file()
        || on_path(env, "zsh")
}

/// The files that `install` writes on this computer, for this user.
pub(crate) fn targets(ctx: &Ctx) -> Vec<Target> {
    let env = &ctx.env;
    let Some(home) = user_home(env) else {
        return Vec::new();
    };
    if cfg!(windows) {
        return vec![Target {
            shell: Shell::PowerShell,
            file: ctx.layout.home.join("completion").join("vis-agent.ps1"),
        }];
    }
    let mut out = vec![Target {
        shell: Shell::Bash,
        file: xdg(env, Var::XdgDataHome, &home, ".local/share")
            .join("bash-completion")
            .join("completions")
            .join(PROGRAM),
    }];
    if has_zsh(env) {
        out.push(Target {
            shell: Shell::Zsh,
            file: home.join(".zfunc").join(format!("_{PROGRAM}")),
        });
    }
    let fish = xdg(env, Var::XdgConfigHome, &home, ".config").join("fish");
    if fish.is_dir() || on_path(env, "fish") {
        out.push(Target {
            shell: Shell::Fish,
            file: fish.join("completions").join(format!("{PROGRAM}.fish")),
        });
    }
    out
}

/// Every place where an earlier install can have left a script.
fn known_files(ctx: &Ctx) -> Vec<PathBuf> {
    let env = &ctx.env;
    let mut out = vec![ctx.layout.home.join("completion").join("vis-agent.ps1")];
    if let Some(home) = user_home(env) {
        out.push(
            xdg(env, Var::XdgDataHome, &home, ".local/share")
                .join("bash-completion")
                .join("completions")
                .join(PROGRAM),
        );
        out.push(home.join(".zfunc").join(format!("_{PROGRAM}")));
        out.push(
            xdg(env, Var::XdgConfigHome, &home, ".config")
                .join("fish")
                .join("completions")
                .join(format!("{PROGRAM}.fish")),
        );
    }
    out
}

/// `text` without the marked completion block.
pub(crate) fn without_block(text: &str) -> String {
    let mut out = String::new();
    let mut inside = false;
    for line in text.split_inclusive('\n') {
        let trimmed = line.trim_end();
        if trimmed == BEGIN {
            inside = true;
        } else if trimmed == END && inside {
            inside = false;
        } else if !inside {
            out.push_str(line);
        }
    }
    out
}

/// The `.zshrc` block for `~/.zfunc`. Without `compinit` in the file, the
/// block also starts the completion system, at the end of the file.
fn zsh_block(text: &str) -> (String, bool) {
    let at_top = text.contains("compinit");
    let mut block = format!("{BEGIN}\nfpath=(\"$HOME/.zfunc\" $fpath)\n");
    if !at_top {
        block.push_str("autoload -Uz compinit && compinit\n");
    }
    block.push_str(END);
    block.push('\n');
    (block, at_top)
}

fn zshrc_with_block(text: &str) -> String {
    let clean = without_block(text);
    let (block, at_top) = zsh_block(&clean);
    if at_top {
        format!("{block}{clean}")
    } else if clean.is_empty() || clean.ends_with('\n') {
        format!("{clean}{block}")
    } else {
        format!("{clean}\n{block}")
    }
}

/// The PowerShell profiles of the user: Windows PowerShell and PowerShell 7.
fn powershell_profiles(env: &Env) -> Vec<PathBuf> {
    let Some(home) = user_home(env) else {
        return Vec::new();
    };
    let documents = home.join("Documents");
    ["WindowsPowerShell", "PowerShell"]
        .into_iter()
        .map(|dir| documents.join(dir).join("Microsoft.PowerShell_profile.ps1"))
        .collect()
}

fn powershell_block(script_file: &Path) -> String {
    let path = script_file.to_string_lossy().replace('\'', "''");
    format!("{BEGIN}\nif (Test-Path '{path}') {{ . '{path}' }}\n{END}\n")
}

/// A profile file with its block replaced. `None` when nothing changes.
fn with_block(path: &Path, block: Option<&str>, at_top: bool) -> io::Result<Option<String>> {
    let text = match fs::read_to_string(path) {
        Ok(text) => text,
        Err(error) if error.kind() == io::ErrorKind::NotFound => String::new(),
        Err(error) => return Err(error),
    };
    let clean = without_block(&text);
    let next = match block {
        None => clean,
        Some(block) if at_top => format!("{block}{clean}"),
        Some(block) if clean.is_empty() || clean.ends_with('\n') => format!("{clean}{block}"),
        Some(block) => format!("{clean}\n{block}"),
    };
    Ok((next != text).then_some(next))
}

fn write(path: &Path, text: &str) -> io::Result<()> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(path, text)
}

pub(crate) const INSTALL_HELP: &str = "Usage: vis-agent completion install

Install completion for detected shells in your user folders.
Restart your shell to load it. No administrator access is needed.

";

/// Explicit installs report any write failure as a command error.
pub(crate) fn install_command(ctx: &Ctx) -> io::Result<()> {
    let targets = targets(ctx);
    if targets.is_empty() {
        return Err(io::Error::other("could not find your home folder"));
    }
    for target in targets {
        write(&target.file, &script(target.shell, PROGRAM))?;
        add_loader(ctx, &target)?;
        ctx.say(&format!("installed completion: {}", target.file.display()));
    }
    ctx.say("restart your shell to load completion");
    Ok(())
}

/// Write the completion scripts. With `profiles`, also add the blocks that
/// load them. A failure is a warning: the installation stays.
pub(crate) fn install(ctx: &Ctx, profiles: bool) {
    let mut written = Vec::new();
    for target in targets(ctx) {
        match write(&target.file, &script(target.shell, PROGRAM)) {
            Ok(()) => written.push(target),
            Err(error) => ctx.warn(&format!(
                "could not write the completion script {}: {error}",
                target.file.display()
            )),
        }
    }
    if profiles {
        for target in &written {
            if let Err(error) = add_loader(ctx, target) {
                ctx.warn(&format!(
                    "could not load the {:?} completion: {error}",
                    target.shell
                ));
            }
        }
    }
    if !written.is_empty() {
        let names: Vec<String> = written
            .iter()
            .map(|t| format!("{:?}", t.shell).to_lowercase())
            .collect();
        ctx.say(&format!(
            "installed shell completion for {} (vis-agent completion --help)",
            names.join(", ")
        ));
    }
}

/// Add the profile block that loads a script, where the shell needs one.
fn add_loader(ctx: &Ctx, target: &Target) -> io::Result<()> {
    match target.shell {
        Shell::Zsh => {
            let Some(home) = user_home(&ctx.env) else {
                return Ok(());
            };
            let rc = zdotdir(&ctx.env, &home).join(".zshrc");
            let zsh_user = ctx
                .env
                .text(Var::Shell)
                .is_some_and(|s| s.ends_with("/zsh"));
            if !rc.exists() && !zsh_user {
                // Do not make a .zshrc for a user of another shell.
                return Ok(());
            }
            let text = match fs::read_to_string(&rc) {
                Ok(text) => text,
                Err(error) if error.kind() == io::ErrorKind::NotFound => String::new(),
                Err(error) => return Err(error),
            };
            if text.contains(".zfunc") && without_block(&text) == text {
                // The user loads ~/.zfunc already.
                return Ok(());
            }
            let next = zshrc_with_block(&text);
            if next != text {
                write(&rc, &next)?;
            }
            Ok(())
        }
        Shell::PowerShell => {
            let block = powershell_block(&target.file);
            for profile in powershell_profiles(&ctx.env) {
                if let Some(text) = with_block(&profile, Some(&block), false)? {
                    write(&profile, &text)?;
                }
            }
            Ok(())
        }
        Shell::Bash => {
            let Some(home) = user_home(&ctx.env) else {
                return Ok(());
            };
            let path = target.file.to_string_lossy().replace('\'', "'\\''");
            let block = format!(
                "{BEGIN}\nif [ -n \"${{BASH_VERSION:-}}\" ] && [ -f '{path}' ]; then\n  . '{path}'\nfi\n{END}\n"
            );
            let login = [".bash_profile", ".bash_login", ".profile"]
                .into_iter()
                .map(|name| home.join(name))
                .find(|path| path.exists())
                .unwrap_or_else(|| home.join(".bash_profile"));
            for rc in [home.join(".bashrc"), login] {
                if let Some(text) = with_block(&rc, Some(&block), false)? {
                    write(&rc, &text)?;
                }
            }
            Ok(())
        }
        Shell::Fish => Ok(()),
    }
}

/// The completion files and profiles that `uninstall` removes or changes.
pub(crate) fn installed(ctx: &Ctx) -> (Vec<PathBuf>, Vec<PathBuf>) {
    let files = known_files(ctx)
        .into_iter()
        .filter(|file| fs::read_to_string(file).is_ok_and(|text| text.contains("__complete")))
        .collect();
    let mut profiles = powershell_profiles(&ctx.env);
    if let Some(home) = user_home(&ctx.env) {
        profiles.push(zdotdir(&ctx.env, &home).join(".zshrc"));
        for name in [".bashrc", ".bash_profile", ".bash_login", ".profile"] {
            profiles.push(home.join(name));
        }
    }
    let profiles = profiles
        .into_iter()
        .filter(|p| fs::read_to_string(p).is_ok_and(|text| text.contains(BEGIN)))
        .collect();
    (files, profiles)
}

/// Remove the completion block from a profile.
pub(crate) fn remove_block(profile: &Path) -> io::Result<bool> {
    let Some(text) = with_block(profile, None, false)? else {
        return Ok(false);
    };
    fs::write(profile, text).map(|()| true)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zshrc_block_goes_before_compinit_or_starts_it() {
        let with = zshrc_with_block("autoload -Uz compinit\ncompinit\n");
        assert!(with.starts_with(&format!(
            "{BEGIN}\nfpath=(\"$HOME/.zfunc\" $fpath)\n{END}\n"
        )));
        assert!(with.ends_with("compinit\n"));
        let without = zshrc_with_block("export A=1");
        assert_eq!(
            without,
            format!(
                "export A=1\n{BEGIN}\nfpath=(\"$HOME/.zfunc\" $fpath)\nautoload -Uz compinit && compinit\n{END}\n"
            )
        );
        // A second install keeps one block, and uninstall removes it.
        assert_eq!(zshrc_with_block(&without), without);
        assert_eq!(without_block(&without), "export A=1\n");
    }

    #[test]
    fn powershell_block_loads_the_script() {
        let block = powershell_block(Path::new("C:\\Users\\a'b\\Vis\\completion\\vis-agent.ps1"));
        assert_eq!(
            block,
            format!(
                "{BEGIN}\nif (Test-Path 'C:\\Users\\a''b\\Vis\\completion\\vis-agent.ps1') {{ . 'C:\\Users\\a''b\\Vis\\completion\\vis-agent.ps1' }}\n{END}\n"
            )
        );
    }
}
