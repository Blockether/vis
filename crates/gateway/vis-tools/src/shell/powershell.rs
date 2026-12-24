//! PowerShell 7 commands for the Windows jail: the executable, the script and the
//! shell argv.

use base64::Engine as _;
use vis_contract::shell::Interpreter;

/// The model verb of the shell: `powershell` on native Windows, else `bash`.
/// The toggle ID stays `bash`.
pub const VERB: &str = if cfg!(windows) { "powershell" } else { "bash" };

/// The interpreter name carried by a shell result.
pub(super) const INTERPRETER: Interpreter = if cfg!(windows) {
    Interpreter::Pwsh
} else {
    Interpreter::Bash
};

/// PowerShell 7 below Program Files. The Windows jail starts a program from
/// Program Files without a copy. Windows PowerShell 5.1 does not start in it.
pub fn executable(program_files: Option<&str>) -> String {
    format!(
        "{}\\PowerShell\\7\\pwsh.exe",
        program_files.unwrap_or("C:\\Program Files")
    )
}

/// The script that runs `command`. The jail cannot list the ancestors of the
/// working directory, so the `VIS:` drive maps to it. An LPAC process cannot
/// ask LSA for its account name, so `whoami` without arguments answers from
/// the `USERDOMAIN` and `USERNAME` values that the host sets. The exit code is the last
/// nonzero native exit code, else 1 when the last statement failed, else 0.
pub fn script(command: &str) -> String {
    format!(
        "$__vis_utf8 = [System.Text.UTF8Encoding]::new($false)\n\
         try {{ [Console]::OutputEncoding = $__vis_utf8 }} catch {{\n\
         \x20 $__vis_out = [System.IO.StreamWriter]::new([Console]::OpenStandardOutput(), $__vis_utf8)\n\
         \x20 $__vis_out.AutoFlush = $true\n\
         \x20 [Console]::SetOut($__vis_out)\n\
         }}\n\
         $OutputEncoding = $__vis_utf8\n\
         $ProgressPreference = 'SilentlyContinue'\n\
         $PSStyle.OutputRendering = 'PlainText'\n\
         $null = New-PSDrive -Name VIS -PSProvider FileSystem -Root ([Environment]::CurrentDirectory) -Scope Global\n\
         Set-Location VIS:\\\n\
         function global:whoami {{\n\
         \x20 if ($args.Count -eq 0 -and $env:USERNAME) {{\n\
         \x20   if ($env:USERDOMAIN) {{ \"$env:USERDOMAIN\\$env:USERNAME\".ToLowerInvariant() }} else {{ $env:USERNAME.ToLowerInvariant() }}\n\
         \x20 }} else {{ & \"$env:SystemRoot\\System32\\whoami.exe\" @args }}\n\
         }}\n\
         $global:LASTEXITCODE = 0\n\
         {command}\n\
         $__vis_ok = $?\n\
         if ($LASTEXITCODE) {{ exit $LASTEXITCODE }}\n\
         if (-not $__vis_ok) {{ exit 1 }}\n"
    )
}

/// The argv that runs `command` in PowerShell 7. The script is encoded, so no
/// command-line quoting can change it.
pub fn argv(executable: &str, command: &str) -> Vec<String> {
    encoded(executable, command, false)
}

/// The argv for a shell request. Each word follows the command as a literal
/// PowerShell string. On a terminal, PowerShell may prompt.
pub fn request_argv(executable: &str, request: &crate::ShellRequest) -> Vec<String> {
    if request.mode == crate::ShellMode::Program {
        return std::iter::once(request.command.clone())
            .chain(request.args.iter().cloned())
            .collect();
    }
    encoded(
        executable,
        &with_args(&request.command, &request.args),
        request.tty,
    )
}

/// The command followed by each word in single quotes. Each quote mark is
/// doubled; PowerShell also reads the typographic single quotes as quotes.
pub fn with_args(command: &str, args: &[String]) -> String {
    args.iter().fold(command.to_owned(), |mut line, word| {
        line.push_str(" '");
        for mark in word.chars() {
            if matches!(
                mark,
                '\'' | '\u{2018}' | '\u{2019}' | '\u{201A}' | '\u{201B}'
            ) {
                line.push(mark);
            }
            line.push(mark);
        }
        line.push('\'');
        line
    })
}

fn encoded(executable: &str, command: &str, interactive: bool) -> Vec<String> {
    let utf16: Vec<u8> = script(command)
        .encode_utf16()
        .flat_map(u16::to_le_bytes)
        .collect();
    let flags: &[&str] = if interactive {
        &[
            "-NoLogo",
            "-NoProfile",
            "-OutputFormat",
            "Text",
            "-EncodedCommand",
        ]
    } else {
        &[
            "-NoLogo",
            "-NoProfile",
            "-NonInteractive",
            "-OutputFormat",
            "Text",
            "-EncodedCommand",
        ]
    };
    std::iter::once(executable)
        .chain(flags.iter().copied())
        .map(str::to_owned)
        .chain([base64::engine::general_purpose::STANDARD.encode(utf16)])
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn encodes_a_script_that_keeps_the_exit_code() {
        let pwsh = executable(Some("D:\\Apps"));
        assert_eq!(pwsh, "D:\\Apps\\PowerShell\\7\\pwsh.exe");
        let argv = argv(&pwsh, "Get-ChildItem | Select-Object -First 3");
        assert_eq!(
            argv[..7],
            [
                pwsh.as_str(),
                "-NoLogo",
                "-NoProfile",
                "-NonInteractive",
                "-OutputFormat",
                "Text",
                "-EncodedCommand"
            ]
        );
        let bytes = base64::engine::general_purpose::STANDARD
            .decode(&argv[7])
            .unwrap();
        let units: Vec<u16> = bytes
            .as_chunks::<2>()
            .0
            .iter()
            .map(|pair| u16::from_le_bytes(*pair))
            .collect();
        let decoded = String::from_utf16(&units).unwrap();
        assert_eq!(decoded, script("Get-ChildItem | Select-Object -First 3"));
        assert!(decoded.contains("\nGet-ChildItem | Select-Object -First 3\n"));
        assert!(decoded.contains("\nSet-Location VIS:\\\n"));
        assert!(decoded.contains("  $__vis_out.AutoFlush = $true\n"));
        assert!(decoded.ends_with(
            "if ($LASTEXITCODE) { exit $LASTEXITCODE }\nif (-not $__vis_ok) { exit 1 }\n"
        ));
    }

    #[test]
    fn appends_each_word_as_a_literal() {
        let words = [
            "a b".to_owned(),
            "it's $HOME".to_owned(),
            "x\u{2019}y".to_owned(),
            String::new(),
        ];
        assert_eq!(
            with_args("Write-Output", &words),
            "Write-Output 'a b' 'it''s $HOME' 'x\u{2019}\u{2019}y' ''"
        );
        assert_eq!(with_args("Get-Date", &[]), "Get-Date");
    }
}
