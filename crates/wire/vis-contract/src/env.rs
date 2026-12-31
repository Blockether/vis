//! The environment variables that Vis reads, sets or refuses, by name.
//!
//! Code names a variable with [`Var`], so a wrong name does not compile. A name that a person, a
//! project or an extension gives is a text. The readers look only at the memory of the process.
//! In a gateway that still reads the login shell, they wait for the values of that shell.

pub mod login;

use std::{
    ffi::{OsStr, OsString},
    fmt,
    path::PathBuf,
    str::FromStr,
};

macro_rules! variables {
    ($($(#[$doc:meta])* $variant:ident => $name:literal,)*) => {
        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub enum Var {
            $($(#[$doc])* $variant,)*
        }

        impl Var {
            pub const ALL: &[Self] = &[$(Self::$variant,)*];

            #[must_use]
            pub const fn name(self) -> &'static str {
                match self {
                    $(Self::$variant => $name,)*
                }
            }

            #[cfg(not(windows))]
            fn exact(name: &str) -> Option<Self> {
                match name {
                    $($name => Some(Self::$variant),)*
                    _ => None,
                }
            }
        }
    };
}

variables! {
    // The person and the operating system.
    /// The home folder of the person. A confined program gets another folder.
    Home => "HOME",
    /// The account name.
    User => "USER",
    /// The account name in System V.
    LogName => "LOGNAME",
    /// The login shell of the person.
    Shell => "SHELL",
    /// The folders with programs.
    Path => "PATH",
    /// The folder for temporary files.
    TmpDir => "TMPDIR",
    /// The language of messages, when no `LC_*` variable is more exact.
    Lang => "LANG",
    /// The languages of messages, in the order of preference.
    Language => "LANGUAGE",
    /// The locale for everything.
    LcAll => "LC_ALL",
    /// The locale of characters.
    LcCtype => "LC_CTYPE",
    /// The time zone.
    Tz => "TZ",

    // Windows.
    /// The home folder of the person on Windows.
    UserProfile => "USERPROFILE",
    /// The account name on Windows.
    UserName => "USERNAME",
    /// The name of this computer on Windows.
    ComputerName => "COMPUTERNAME",
    /// The domain of the account.
    UserDomain => "USERDOMAIN",
    /// The application data that follows the person to another computer.
    AppData => "APPDATA",
    /// The application data of this computer.
    LocalAppData => "LOCALAPPDATA",
    /// The folder for temporary files on Windows.
    Temp => "TEMP",
    /// The older name of `TEMP`.
    Tmp => "TMP",
    /// The folder of Windows.
    SystemRoot => "SystemRoot",
    /// The older name of `SystemRoot`.
    WinDir => "WINDIR",
    /// The drive of Windows.
    SystemDrive => "SystemDrive",
    /// The command interpreter.
    ComSpec => "COMSPEC",
    /// The file endings of programs.
    PathExt => "PATHEXT",
    /// The folder of installed programs.
    ProgramFiles => "ProgramFiles",
    /// The folder of installed 32-bit programs.
    ProgramFilesX86 => "ProgramFiles(x86)",
    /// The folders of PowerShell modules.
    PsModulePath => "PSMODULEPATH",
    /// The folder of Scoop.
    Scoop => "SCOOP",
    /// The folder of the Scoop programs for all accounts.
    ScoopGlobal => "SCOOP_GLOBAL",
    /// The socket to Windows, when Linux runs in WSL.
    WslInterop => "WSL_INTEROP",
    /// The name of the WSL distribution.
    WslDistroName => "WSL_DISTRO_NAME",

    // The base folders of XDG.
    /// The cache files of the person.
    XdgCacheHome => "XDG_CACHE_HOME",
    /// The settings of the person.
    XdgConfigHome => "XDG_CONFIG_HOME",
    /// The data of the person.
    XdgDataHome => "XDG_DATA_HOME",
    /// The state files of the person.
    XdgStateHome => "XDG_STATE_HOME",
    /// The folders with settings for all accounts.
    XdgConfigDirs => "XDG_CONFIG_DIRS",
    /// The folders with data for all accounts.
    XdgDataDirs => "XDG_DATA_DIRS",
    /// The sockets of the login session.
    XdgRuntimeDir => "XDG_RUNTIME_DIR",

    // The terminal and the state of a shell.
    /// The kind of terminal.
    Term => "TERM",
    /// The colours of the terminal.
    ColorTerm => "COLORTERM",
    /// Any text turns colours off.
    NoColor => "NO_COLOR",
    /// The width of the terminal.
    Columns => "COLUMNS",
    /// The height of the terminal.
    Lines => "LINES",
    /// The program that shows long output.
    Pager => "PAGER",
    /// The tab of iTerm.
    ItermSessionId => "ITERM_SESSION_ID",
    /// The socket of tmux.
    Tmux => "TMUX",
    /// The pane of tmux.
    TmuxPane => "TMUX_PANE",
    /// The session of `screen`.
    Sty => "STY",
    /// The window of `screen`.
    Window => "WINDOW",
    /// The last argument of the previous command.
    LastArgument => "_",
    /// The current folder of the shell.
    Pwd => "PWD",
    /// The previous folder of the shell.
    OldPwd => "OLDPWD",
    /// How many shells run in each other.
    ShellLevel => "SHLVL",
    /// The prompt of the shell.
    Ps1 => "PS1",
    /// The prompt for the rest of a command.
    Ps2 => "PS2",
    /// The mark before a traced command.
    Ps4 => "PS4",
    /// The command that Bash runs before each prompt.
    PromptCommand => "PROMPT_COMMAND",
    /// The log limit that macOS gives to a terminal.
    OsLogRateLimit => "OSLogRateLimit",

    // Variables that change how a program starts. An extension cannot ask for them.
    /// The file that Bash runs before a script.
    BashEnv => "BASH_ENV",
    /// The file that `sh` runs before a script.
    ShellFile => "ENV",
    /// The options of a shell.
    ShellOpts => "SHELLOPTS",
    /// The options of Bash.
    BashOpts => "BASHOPTS",
    /// The characters that separate words in a shell.
    Ifs => "IFS",
    /// The modules of the character converter in glibc.
    GconvPath => "GCONV_PATH",
    /// The locales of glibc.
    LocPath => "LOCPATH",
    /// The message files of a C library.
    NlsPath => "NLSPATH",
    /// The file with other names of hosts.
    HostAliases => "HOSTALIASES",
    /// The settings of the name resolver.
    ResolvHostConf => "RESOLV_HOST_CONF",

    // Sockets and secrets of the person.
    /// The socket of the desktop bus.
    DbusSessionBusAddress => "DBUS_SESSION_BUS_ADDRESS",
    /// The socket of the SSH agent.
    SshAuthSock => "SSH_AUTH_SOCK",
    /// The socket of the GnuPG agent.
    GpgAgentInfo => "GPG_AGENT_INFO",
    /// The address of a database, often with its password.
    DatabaseUrl => "DATABASE_URL",

    // The network.
    /// The proxy for `http` addresses.
    HttpProxy => "HTTP_PROXY",
    /// The proxy for `https` addresses.
    HttpsProxy => "HTTPS_PROXY",
    /// The proxy for each address.
    AllProxy => "ALL_PROXY",
    /// The hosts that need no proxy.
    NoProxy => "NO_PROXY",
    /// `HTTP_PROXY` in the usual lower case. `curl` reads only this name.
    LowerHttpProxy => "http_proxy",
    /// `HTTPS_PROXY` in lower case.
    LowerHttpsProxy => "https_proxy",
    /// `ALL_PROXY` in lower case.
    LowerAllProxy => "all_proxy",
    /// `NO_PROXY` in lower case.
    LowerNoProxy => "no_proxy",
    /// A file with the trusted certificates.
    SslCertFile => "SSL_CERT_FILE",
    /// A folder with the trusted certificates.
    SslCertDir => "SSL_CERT_DIR",
    /// The trusted certificates of `curl`.
    CurlCaBundle => "CURL_CA_BUNDLE",

    // Git and GitHub.
    /// The folder of the repository.
    GitDir => "GIT_DIR",
    /// The folder that the working trees of one repository share.
    GitCommonDir => "GIT_COMMON_DIR",
    /// The folder of the working tree.
    GitWorkTree => "GIT_WORK_TREE",
    /// `1` skips the settings for all accounts.
    GitConfigNoSystem => "GIT_CONFIG_NOSYSTEM",
    /// The file with the settings of the person.
    GitConfigGlobal => "GIT_CONFIG_GLOBAL",
    /// `1` skips the attributes for all accounts.
    GitAttrNoSystem => "GIT_ATTR_NOSYSTEM",
    /// `0` fails instead of a question for a password.
    GitTerminalPrompt => "GIT_TERMINAL_PROMPT",
    /// `0` takes no lock for a read.
    GitOptionalLocks => "GIT_OPTIONAL_LOCKS",
    /// `1` ignores replaced objects.
    GitNoReplaceObjects => "GIT_NO_REPLACE_OBJECTS",
    /// The transports that Git can use.
    GitAllowProtocol => "GIT_ALLOW_PROTOCOL",
    /// `1` leaves large files as pointers.
    GitLfsSkipSmudge => "GIT_LFS_SKIP_SMUDGE",
    /// The program that shows long output of Git.
    GitPager => "GIT_PAGER",
    /// The GitHub key of `gh`.
    GhToken => "GH_TOKEN",
    /// The GitHub key in a workflow.
    GithubToken => "GITHUB_TOKEN",
    /// `1` stops the questions of `gh`.
    GhPromptDisabled => "GH_PROMPT_DISABLED",

    // Tools of a language: settings, caches and installed versions.
    /// The options of each Node.js process.
    NodeOptions => "NODE_OPTIONS",
    /// `1` makes Node.js use the proxy.
    NodeUseEnvProxy => "NODE_USE_ENV_PROXY",
    /// The options of each Bun process.
    BunOptions => "BUN_OPTIONS",
    /// The folder of Bun.
    BunInstall => "BUN_INSTALL",
    /// The package cache of Bun.
    BunInstallCacheDir => "BUN_INSTALL_CACHE_DIR",
    /// The folder of Deno.
    DenoDir => "DENO_DIR",
    /// `0` stops the question before Corepack downloads.
    CorepackDownloadPrompt => "COREPACK_ENABLE_DOWNLOAD_PROMPT",
    /// The package cache of npm.
    NpmCache => "npm_config_cache",
    /// The package cache of npm in capital letters.
    UpperNpmCache => "NPM_CONFIG_CACHE",
    /// `true` keeps npm off the network.
    NpmOffline => "npm_config_offline",
    /// `false` makes `npx` refuse a new package instead of a question.
    NpmYes => "npm_config_yes",
    /// The package store of pnpm.
    PnpmStore => "npm_config_store_dir",
    /// The package store of pnpm in its own name.
    PnpmStoreDir => "PNPM_STORE_DIR",
    /// The package cache of Yarn 1.
    YarnCacheFolder => "YARN_CACHE_FOLDER",
    /// The folder of later Yarn versions.
    YarnGlobalFolder => "YARN_GLOBAL_FOLDER",
    /// The folder of nvm.
    NvmDir => "NVM_DIR",
    /// The folder of nvm for Windows.
    NvmHome => "NVM_HOME",
    /// The folder of fnm.
    FnmDir => "FNM_DIR",
    /// The folder of Volta.
    VoltaHome => "VOLTA_HOME",
    /// The folder of mise.
    MiseDataDir => "MISE_DATA_DIR",
    /// The folder of asdf.
    AsdfDataDir => "ASDF_DATA_DIR",
    /// The folder of Homebrew.
    HomebrewPrefix => "HOMEBREW_PREFIX",
    /// The folder of pyenv.
    PyenvRoot => "PYENV_ROOT",
    /// The active virtual environment.
    VirtualEnv => "VIRTUAL_ENV",
    /// The active Conda environment.
    CondaPrefix => "CONDA_PREFIX",
    /// The package cache of uv.
    UvCacheDir => "UV_CACHE_DIR",
    /// `1` keeps uv off the network.
    UvOffline => "UV_OFFLINE",
    /// The package cache of pip.
    PipCacheDir => "PIP_CACHE_DIR",
    /// `1` stops the questions of pip.
    PipNoInput => "PIP_NO_INPUT",
    /// The folder of Poetry caches and environments.
    PoetryCacheDir => "POETRY_CACHE_DIR",
    /// `true` puts the Poetry environment into the project.
    PoetryVenvInProject => "POETRY_VIRTUALENVS_IN_PROJECT",
    /// The package cache of Pipenv.
    PipenvCacheDir => "PIPENV_CACHE_DIR",
    /// `1` puts the Pipenv environment into the project.
    PipenvVenvInProject => "PIPENV_VENV_IN_PROJECT",
    /// The data file of coverage.py.
    CoverageFile => "COVERAGE_FILE",
    /// How many threads a Rust tool starts.
    RayonNumThreads => "RAYON_NUM_THREADS",
    /// The folder of Cargo.
    CargoHome => "CARGO_HOME",
    /// The folder of Cargo results.
    CargoTargetDir => "CARGO_TARGET_DIR",
    /// The folder of Cargo intermediate files.
    CargoBuildDir => "CARGO_BUILD_BUILD_DIR",
    /// The compiler options that Cargo passes.
    CargoEncodedRustFlags => "CARGO_ENCODED_RUSTFLAGS",
    /// The link-time optimization of a release build.
    CargoReleaseLto => "CARGO_PROFILE_RELEASE_LTO",
    /// How many parts of a release build compile side by side.
    CargoReleaseCodegenUnits => "CARGO_PROFILE_RELEASE_CODEGEN_UNITS",
    /// `true` keeps the compiled parts of a release build.
    CargoReleaseIncremental => "CARGO_PROFILE_RELEASE_INCREMENTAL",
    /// The compiler options of a person.
    RustFlags => "RUSTFLAGS",
    /// The folder of rustup.
    RustupHome => "RUSTUP_HOME",
    /// The file for a coverage profile of LLVM.
    LlvmProfileFile => "LLVM_PROFILE_FILE",
    /// The folder of Go code and packages.
    GoPath => "GOPATH",
    /// The folder of the Go installation.
    GoRoot => "GOROOT",
    /// The folder where Go installs programs.
    GoBin => "GOBIN",
    /// The package cache of Go.
    GoModCache => "GOMODCACHE",
    /// The folder of the Java installation.
    JavaHome => "JAVA_HOME",
    /// The `java` program that the Clojure and Leiningen scripts start.
    JavaCmd => "JAVA_CMD",
    /// The local Maven repository of Leiningen.
    MavenLocalRepo => "MAVEN_LOCAL_REPO",
    /// The folder of Clojure settings.
    CljConfig => "CLJ_CONFIG",
    /// The folder of the Clojure class path cache.
    CljCache => "CLJ_CACHE",
    /// The folder of Clojure Git dependencies.
    GitLibs => "GITLIBS",
    /// The folder of Leiningen.
    LeinHome => "LEIN_HOME",
    /// The folder of Gradle.
    GradleUserHome => "GRADLE_USER_HOME",
    /// The folder of SDKMAN.
    SdkmanDir => "SDKMAN_DIR",
    /// The folder of the active Xcode.
    DeveloperDir => "DEVELOPER_DIR",
    /// The temporary folder of Chromium on macOS.
    ChromiumTmpDir => "MAC_CHROMIUM_TMPDIR",
    /// The folder of the settings of Zsh.
    ZshFolder => "ZDOTDIR",
    /// The key of Hugging Face.
    HfToken => "HF_TOKEN",
    /// The older name of `HF_TOKEN`.
    HuggingFaceHubToken => "HUGGING_FACE_HUB_TOKEN",
    /// `1` keeps the Hugging Face library off the network.
    HfHubOffline => "HF_HUB_OFFLINE",

    // The settings of Vis that a person can set.
    /// The state folder of Vis.
    VisHome => "VIS_HOME",
    /// The database file.
    DbPath => "VIS_DB_PATH",
    /// The folder for the files of a running gateway.
    RuntimeDir => "VIS_RUNTIME_DIR",
    /// `0` leaves the login shell unread.
    LoginEnv => "VIS_LOGIN_ENV",
    /// The name that Vis has for itself.
    AgentName => "VIS_AGENT_NAME",
    /// The name of this computer in Companion.
    MachineName => "VIS_MACHINE_NAME",
    /// The gateway that a command uses.
    GatewayUrl => "VIS_GATEWAY_URL",
    /// The key of that gateway.
    GatewayToken => "VIS_GATEWAY_TOKEN",
    /// The address that a pairing code gives to a phone.
    GatewayAdvertise => "VIS_GATEWAY_ADVERTISE",
    /// The port of a gateway that a command starts.
    GatewayStartPort => "VIS_GATEWAY_START_PORT",
    /// The process that owns the gateway. The gateway stops with it.
    GatewayOwnerPid => "VIS_GATEWAY_OWNER_PID",
    /// The folder with the files of the release beside the gateway.
    GatewayResources => "VIS_GATEWAY_RESOURCES",
    /// How many turns run at once.
    MaxConcurrentTurns => "VIS_GATEWAY_MAX_CONCURRENT_TURNS",
    /// The memory for the replay of events.
    EventReplayBudgetBytes => "VIS_EVENT_REPLAY_BUDGET_BYTES",
    /// The language runtime of a new session.
    Runtime => "VIS_RUNTIME",
    /// The folder with the extensions of the person.
    ExtensionsDir => "VIS_EXTENSIONS_DIR",
    /// The folder with the web Companion.
    WebDir => "VIS_WEB_DIR",
    /// The folder with the manual.
    DocsDir => "VIS_DOCS_DIR",
    /// The folder with the native bridge of the tools.
    BridgeDir => "VIS_BRIDGE_DIR",
    /// The program that opens a file for a person.
    FileEditor => "VIS_FILE_EDITOR",
    /// How long an idle session worker stays, in milliseconds.
    WorkerIdleTtlMs => "VIS_ENV_IDLE_TTL_MS",
    /// The time between two checks for idle session workers, in milliseconds.
    WorkerReaperIntervalMs => "VIS_ENV_REAPER_INTERVAL_MS",
    /// How long the idle extension workers of a session stay, in milliseconds.
    ExtensionIdleTtlMs => "VIS_EXTENSION_IDLE_TTL_MS",
    /// How many idle sessions keep their extension workers.
    ExtensionCacheMax => "VIS_EXTENSION_CACHE_MAX",
    /// The time between two checks for idle extension workers, in milliseconds.
    ExtensionReaperIntervalMs => "VIS_EXTENSION_REAPER_INTERVAL_MS",
    /// How long an idle Shell registry stays, in milliseconds.
    SdkShellIdleTtlMs => "VIS_SDK_SHELL_IDLE_TTL_MS",
    /// The time between two checks for idle Shell registries, in milliseconds.
    SdkShellReaperIntervalMs => "VIS_SDK_SHELL_REAPER_INTERVAL_MS",
    /// How long the caches of an idle session stay, in milliseconds.
    SessionIdleTtlMs => "VIS_SESSION_IDLE_TTL_MS",
    /// How long an idle file index stays, in milliseconds.
    FileIndexIdleTtlMs => "VIS_FILE_INDEX_IDLE_TTL_MS",
    /// The time between two checks for idle file indexes, in milliseconds.
    FileIndexReaperIntervalMs => "VIS_FILE_INDEX_REAPER_INTERVAL_MS",
    /// How many days a full tool output stays.
    OutputRetentionDays => "VIS_OUTPUT_RETENTION_DAYS",
    /// How many days a log file stays.
    LogRetentionDays => "VIS_LOG_RETENTION_DAYS",
    /// The size of all log files, in megabytes.
    LogMaxMb => "VIS_LOG_MAX_MB",
    /// `1` logs the requests to models. `detail` logs more.
    LlmMetrics => "VIS_LLM_METRICS",
    /// `1` logs the work of the database.
    StoreMetrics => "VIS_STORE_METRICS",
    /// A file with the trusted certificates, for Vis alone.
    CaCert => "VIS_CA_CERT",
    /// The folder with speech models.
    SpeechModelsDir => "VIS_SPEECH_MODELS_DIR",
    /// The engine that turns speech into text.
    SpeechTranscriptionEngine => "VIS_SPEECH_TRANSCRIPTION_ENGINE",
    /// The engine that turns text into speech.
    SpeechSynthesisEngine => "VIS_SPEECH_SYNTHESIS_ENGINE",
    /// The folder with decision models.
    DecisionModelsDir => "VIS_DECISION_MODELS_DIR",
    /// The `llama.cpp` library for D1 and for text.
    D1LibDir => "VIS_D1_LIB_DIR",
    /// The `llama.cpp` library for D3.
    D3LibDir => "VIS_D3_LIB_DIR",
    /// The `java` arguments that start the Clojure worker, in place of the bundled one.
    ClojureCommand => "VIS_LANG_CLOJURE_COMMAND",
    /// How long an idle language REPL stays, in seconds.
    LangIdleS => "VIS_LANG_IDLE_S",

    // Push messages and the accounts of model providers.
    /// The relay that sends push messages.
    PushRelayUrl => "VIS_PUSH_RELAY_URL",
    /// The contact that Web Push gives to a browser vendor.
    WebPushSubject => "VIS_WEB_PUSH_SUBJECT",
    /// The file with the APNs key.
    VisApnsKeyPath => "VIS_APNS_KEY_PATH",
    /// The ID of the APNs key.
    VisApnsKeyId => "VIS_APNS_KEY_ID",
    /// The Apple team of the key.
    VisApnsTeamId => "VIS_APNS_TEAM_ID",
    /// The app that gets the messages.
    VisApnsTopic => "VIS_APNS_TOPIC",
    /// `sandbox` for an app from Xcode.
    VisApnsEnv => "VIS_APNS_ENV",
    /// The APNs server.
    VisApnsEndpoint => "VIS_APNS_ENDPOINT",
    /// The APNs server for an app from Xcode.
    VisApnsSandboxEndpoint => "VIS_APNS_SANDBOX_ENDPOINT",
    /// The service account of FCM as JSON.
    VisFcmServiceAccount => "VIS_FCM_SERVICE_ACCOUNT",
    /// The file with that service account.
    VisFcmServiceAccountPath => "VIS_FCM_SERVICE_ACCOUNT_PATH",
    /// The Firebase project.
    VisFcmProjectId => "VIS_FCM_PROJECT_ID",
    /// The FCM server.
    VisFcmEndpoint => "VIS_FCM_ENDPOINT",
    /// The GitHub Enterprise host of Copilot.
    CopilotEnterpriseDomain => "VIS_COPILOT_ENTERPRISE_DOMAIN",
    /// The keychain file with the Copilot account.
    CopilotKeychain => "VIS_COPILOT_KEYCHAIN",
    /// The secret of the stock Antigravity client.
    AntigravityClientSecret => "VIS_ANTIGRAVITY_CLIENT_SECRET",
    /// The Antigravity client of an operator.
    AntigravityAppClientId => "VIS_ANTIGRAVITY_APP_CLIENT_ID",
    /// The secret of that client.
    AntigravityAppClientSecret => "VIS_ANTIGRAVITY_APP_CLIENT_SECRET",
    /// The Anthropic client of an operator.
    AnthropicAppClientId => "VIS_ANTHROPIC_APP_CLIENT_ID",
    /// The secret of that client.
    AnthropicAppClientSecret => "VIS_ANTHROPIC_APP_CLIENT_SECRET",

    // The `vis-agent` command.
    /// The folder for the commands.
    InstallDir => "VIS_INSTALL_DIR",
    /// The folder for the desktop application.
    ApplicationsDir => "VIS_APPLICATIONS_DIR",
    /// The address with the releases of Vis.
    AgentReleases => "VIS_AGENT_RELEASES",
    /// The GitHub repository of those releases.
    AgentRepoSlug => "VIS_REPO_SLUG",
    /// The release archive that the installer script already has on disk.
    AgentArchive => "VIS_AGENT_ARCHIVE",
    /// The address with the releases of the desktop application.
    DesktopReleases => "VIS_DESKTOP_RELEASES",
    /// The GitHub repository of those releases.
    DesktopRepoSlug => "VIS_DESKTOP_REPO_SLUG",
    /// The Git address of the source for a development build.
    GatewayRepoUrl => "VIS_GATEWAY_REPO_URL",
    /// How many files a development build compiles side by side.
    BuildJobs => "VIS_BUILD_JOBS",

    // What Vis tells its own processes. A person does not set these.
    /// `1` for a gateway that a command started and can stop.
    GatewayManaged => "VIS_GATEWAY_MANAGED",
    /// The build of the gateway that started the worker.
    HostBuild => "VIS_HOST_BUILD",
    /// The home folder of the person, also when `HOME` is another folder.
    UserHome => "VIS_USER_HOME",
    /// The folder for the temporary files of a session.
    SessionTmpDir => "VIS_SESSION_TMPDIR",
    /// The descriptor of the socket between a worker and the gateway.
    SessionChannel => "VIS_FD_CHANNEL",
    /// The approved programs of an extension: a JSON object with their paths by name.
    Executables => "VIS_EXTENSION_EXECUTABLES",
    /// The sound file for the player on Windows.
    PreviewSoundPath => "VIS_PREVIEW_SOUND_PATH",
    /// The program that a PowerShell command looks for.
    Program => "VIS_PROGRAM",
    /// The folder where a language REPL meets its extension.
    LangRendezvous => "VIS_LANG_RENDEZVOUS",
    /// The file that gets the output of a language command.
    LangOut => "VIS_LANG_OUT",
    /// The file that gets the errors of a language command.
    LangErr => "VIS_LANG_ERR",
    /// The Maven repository that the Clojure launcher uses.
    ClojureMavenRepo => "VIS_LANG_CLOJURE_MAVEN_REPO",
    /// How long the idle Clojure worker stays, in minutes.
    ClojureIdleMinutes => "VIS_LANG_CLOJURE_IDLE_MINUTES",
    /// How long an idle Clojure REPL stays, in milliseconds.
    ClojureReplIdleMs => "VIS_CLJ_REPL_IDLE_MS",
    /// The port where the Rust REPL meets its extension.
    RustReplPort => "VIS_RS_PORT",
    /// The folder for the files of the Rust REPL.
    RustReplScratch => "VIS_RS_SCRATCH",
    /// `1` prepares the Rust REPL before its first request.
    RustReplPreheat => "VIS_RS_PREHEAT",

    // The keys of model providers.
    /// The key of Alibaba Coding Plan.
    AlibabaCodingPlanApiKey => "ALIBABA_CODING_PLAN_API_KEY",
    /// The key of Alibaba Token Plan.
    AlibabaTokenPlanApiKey => "ALIBABA_TOKEN_PLAN_API_KEY",
    /// The key of Vercel AI Gateway.
    AiGatewayApiKey => "AI_GATEWAY_API_KEY",
    /// The key of Anthropic.
    AnthropicApiKey => "ANTHROPIC_API_KEY",
    /// The key of Cerebras.
    CerebrasApiKey => "CEREBRAS_API_KEY",
    /// The key of Cohere.
    CohereApiKey => "COHERE_API_KEY",
    /// The GitHub key for Copilot.
    CopilotGithubToken => "COPILOT_GITHUB_TOKEN",
    /// The key of Alibaba Cloud Model Studio.
    DashscopeApiKey => "DASHSCOPE_API_KEY",
    /// The key of DeepInfra.
    DeepinfraApiKey => "DEEPINFRA_API_KEY",
    /// The key of DeepSeek.
    DeepseekApiKey => "DEEPSEEK_API_KEY",
    /// The key of Fireworks AI.
    FireworksApiKey => "FIREWORKS_API_KEY",
    /// The key of Groq.
    GroqApiKey => "GROQ_API_KEY",
    /// The key of Kimi.
    KimiApiKey => "KIMI_API_KEY",
    /// The key of MiniMax.
    MinimaxApiKey => "MINIMAX_API_KEY",
    /// The key of MiniMax Coding Plan.
    MinimaxCodingPlanApiKey => "MINIMAX_CODING_PLAN_API_KEY",
    /// The key of Mistral.
    MistralApiKey => "MISTRAL_API_KEY",
    /// The key of Moonshot AI.
    MoonshotApiKey => "MOONSHOT_API_KEY",
    /// The key of NVIDIA.
    NvidiaApiKey => "NVIDIA_API_KEY",
    /// The key of OpenAI.
    OpenaiApiKey => "OPENAI_API_KEY",
    /// The key of OpenCode Go.
    OpencodeApiKey => "OPENCODE_API_KEY",
    /// The key of OpenCode Zen.
    OpencodeZenApiKey => "OPENCODE_ZEN_API_KEY",
    /// The key of OpenRouter.
    OpenrouterApiKey => "OPENROUTER_API_KEY",
    /// The key of Perplexity.
    PerplexityApiKey => "PERPLEXITY_API_KEY",
    /// The key of SambaNova.
    SambanovaApiKey => "SAMBANOVA_API_KEY",
    /// The key of SiliconFlow.
    SiliconflowApiKey => "SILICONFLOW_API_KEY",
    /// The key of Together AI.
    TogetherApiKey => "TOGETHER_API_KEY",
    /// The key of xAI.
    XaiApiKey => "XAI_API_KEY",
    /// The key of Xiaomi.
    XiaomiApiKey => "XIAOMI_API_KEY",
    /// The key of Z.ai.
    ZaiApiKey => "ZAI_API_KEY",
    /// The key of Z.ai Coding Plan.
    ZaiCodingApiKey => "ZAI_CODING_API_KEY",

    // The settings of the push relay, which is another program.
    /// The socket address where the relay listens.
    RelayBind => "RELAY_BIND",
    /// The public address of the relay.
    RelayOrigin => "RELAY_ORIGIN",
    /// The key that seals a grant.
    RelaySealKey => "RELAY_SEAL_KEY",
    /// The earlier key, for grants that are still valid.
    RelaySealKeyPrevious => "RELAY_SEAL_KEY_PREVIOUS",
    /// How many days a grant is valid.
    RelayGrantTtlDays => "GRANT_TTL_DAYS",
    /// The largest request.
    RelayMaxRequestBytes => "MAX_REQUEST_BYTES",
    /// The APNs server for a grant that names none.
    RelayApnsDefaultEnv => "APNS_DEFAULT_ENV",
    /// The ID of the APNs key.
    RelayApnsKeyId => "APNS_KEY_ID",
    /// The APNs key.
    RelayApnsKey => "APNS_KEY_P8",
    /// The Apple team of the key.
    RelayApnsTeamId => "APNS_TEAM_ID",
    /// The app that gets the messages.
    RelayApnsTopic => "APNS_TOPIC",
    /// The service account of FCM as JSON.
    RelayFcmServiceAccount => "FCM_SERVICE_ACCOUNT",
}

impl Var {
    /// The variable that the operating system means by `name`. Windows ignores the case.
    #[must_use]
    pub fn of(name: &str) -> Option<Self> {
        #[cfg(not(windows))]
        return Self::exact(name);
        #[cfg(windows)]
        Self::ALL
            .iter()
            .copied()
            .find(|var| var.name().eq_ignore_ascii_case(name))
    }

    /// The value, when it is more than spaces.
    #[must_use]
    pub fn os(self) -> Option<OsString> {
        filled(read(self.name()))
    }

    /// [`Var::os`] without the wait for the login shell: the value that the process has now.
    #[must_use]
    pub fn now(self) -> Option<OsString> {
        filled(std::env::var_os(self))
    }

    /// The value as text, when it is Unicode and more than spaces.
    #[must_use]
    pub fn text(self) -> Option<String> {
        self.os()?.into_string().ok()
    }

    /// The value as a path, when it is more than spaces.
    #[must_use]
    pub fn path(self) -> Option<PathBuf> {
        self.os().map(PathBuf::from)
    }

    /// The value as a number. A text that is no number counts as no value.
    #[must_use]
    pub fn number<T: FromStr>(self) -> Option<T> {
        self.text()?.trim().parse().ok()
    }

    /// Whether the value is `1`.
    #[must_use]
    pub fn is_on(self) -> bool {
        read(self.name()).is_some_and(|value| value == "1")
    }

    /// Whether the process has the variable, also with an empty value.
    #[must_use]
    pub fn is_set(self) -> bool {
        read(self.name()).is_some()
    }
}

/// The value of any variable of this process, as it is. While the login shell has not answered,
/// a name that this shell can still give or complete holds the thread: see [`login`].
#[must_use]
pub fn read(name: &str) -> Option<OsString> {
    if cfg!(unix) && login::is_pending() && login::gives(name) {
        let value = std::env::var_os(name);
        if value.is_some() && name != Var::Path.name() {
            return value;
        }
        login::wait();
    }
    std::env::var_os(name)
}

/// All variables of this process, with those of the login shell.
#[must_use]
pub fn all() -> std::env::VarsOs {
    login::wait();
    std::env::vars_os()
}

/// [`all`] as text. A value that is not Unicode gets replacement characters.
pub fn texts() -> impl Iterator<Item = (String, String)> {
    let text = |value: OsString| match value.into_string() {
        Ok(text) => text,
        Err(value) => value.to_string_lossy().into_owned(),
    };
    all().map(move |(name, value)| (text(name), text(value)))
}

/// A value that is more than spaces. A variable with a blank value counts as not set.
#[must_use]
pub fn filled(value: Option<OsString>) -> Option<OsString> {
    value.filter(|value| !value.as_encoded_bytes().trim_ascii().is_empty())
}

/// The home folder of the person in the environment of this process.
#[must_use]
pub fn home() -> Option<PathBuf> {
    home_in(|var| read(var.name()))
}

/// The home folder of the person in another environment: `HOME`, or `USERPROFILE` on Windows.
pub fn home_in(read: impl Fn(Var) -> Option<OsString>) -> Option<PathBuf> {
    let windows = || filled(read(Var::UserProfile)).filter(|_| cfg!(windows));
    filled(read(Var::Home)).or_else(windows).map(PathBuf::from)
}

/// Whether `list` has `name` in any case. A list of refused names asks this on each system,
/// because a program can read its variables without case.
#[must_use]
pub fn is_refused(list: &[Var], name: &[u8]) -> bool {
    list.iter()
        .any(|var| var.name().as_bytes().eq_ignore_ascii_case(name))
}

/// Whether only Vis gives this name.
#[must_use]
pub fn is_own(name: &str) -> bool {
    name.get(..4)
        .is_some_and(|start| start.eq_ignore_ascii_case("VIS_"))
}

impl fmt::Display for Var {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

impl AsRef<OsStr> for Var {
    fn as_ref(&self) -> &OsStr {
        OsStr::new(self.name())
    }
}

impl AsRef<str> for Var {
    fn as_ref(&self) -> &str {
        self.name()
    }
}

impl From<Var> for String {
    fn from(var: Var) -> Self {
        var.name().to_owned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_name_is_there_once() {
        for (n, var) in Var::ALL.iter().enumerate() {
            assert!(
                Var::ALL[..n].iter().all(|other| other.name() != var.name()),
                "{var}"
            );
            assert!(
                Var::of(var.name())
                    .is_some_and(|found| found.name().eq_ignore_ascii_case(var.name()))
            );
        }
        assert_eq!(Var::of("VIS_NO_SUCH_NAME"), None);
    }

    #[test]
    fn a_refused_name_has_no_other_case_to_pass() {
        assert!(is_refused(&[Var::SystemRoot], b"SYSTEMROOT"));
        assert!(!is_refused(&[Var::SystemRoot], b"SYSTEMROOTS"));
        assert!(is_own("vis_home") && !is_own("VIS") && !is_own("ż"));
    }

    #[test]
    fn a_blank_home_is_no_home() {
        let read = |var| match var {
            Var::Home => Some(" ".into()),
            _ => Some("/users/a".into()),
        };
        assert_eq!(home_in(read), cfg!(windows).then(|| "/users/a".into()));
        assert_eq!(home_in(|var| Some(var.name().into())), Some("HOME".into()));
    }
}
