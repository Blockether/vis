mod cli;
mod diagnostic;
mod navigator;
mod network;
use vis_tui::state;
mod terminal;
mod transcript;
mod view;
use vis_tui::voice;

use anyhow::Result;
use cli::{Command, Options};
use crossterm::event::{Event, EventStream, KeyCode, KeyEventKind, KeyModifiers};
use futures::StreamExt;
use state::{App, Message};
use std::{
    io::{self, Write},
    process::ExitCode,
    time::Duration,
};
use tokio::{
    sync::{mpsc, oneshot},
    time::{sleep, timeout},
};
use vis_tui_theme::{
    AUTO_ID, Theme,
    system::{self, Report},
};
use vis_tui_wire::{Target, target::vis_home};

fn main() -> ExitCode {
    let args: Vec<_> = std::env::args_os().skip(1).collect();
    let command = match cli::parse(args.iter().map(|arg| arg.to_string_lossy().into_owned())) {
        Ok(command) => command,
        Err(error) => {
            println!("{error}");
            return ExitCode::from(2);
        }
    };
    match command {
        Command::Help => {
            let _ = io::stdout().write_all(cli::HELP.as_bytes());
        }
        Command::Version => println!("{}", cli::version()),
        Command::CheckAudio => voice::check(),
        Command::Run(opts) => {
            let target = match Target::from_env(opts.gateway.as_deref(), opts.token.as_deref()) {
                Ok(target) => target,
                Err(error) => {
                    println!("vis-agent: {error}");
                    return ExitCode::from(2);
                }
            };
            if target.wants_managed_launcher() {
                let env_token = std::env::var("VIS_GATEWAY_TOKEN").ok();
                match launch_managed(&args, opts.token.as_deref().or(env_token.as_deref())) {
                    Ok(code) => return ExitCode::from(code),
                    Err(error) if error.kind() == io::ErrorKind::NotFound => {}
                    Err(error) => {
                        println!("vis-agent: {error}");
                        return ExitCode::FAILURE;
                    }
                }
            }
            let result = tokio::runtime::Builder::new_multi_thread()
                .worker_threads(2)
                .enable_all()
                .build()
                .map_err(anyhow::Error::from)
                .and_then(|runtime| runtime.block_on(run(*opts, target)));
            match result {
                Ok(code) => return ExitCode::from(code),
                Err(error) => {
                    println!("vis-agent: fatal error - {error}");
                    return ExitCode::FAILURE;
                }
            }
        }
    }
    ExitCode::SUCCESS
}

fn launch_managed(args: &[std::ffi::OsString], token: Option<&str>) -> io::Result<u8> {
    let exe = std::env::current_exe()?;
    let mut launcher = vis_tui_wire::target::managed_launch(&exe, args, token);
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        Err(launcher.exec())
    }
    #[cfg(not(unix))]
    {
        Ok(launcher
            .status()?
            .code()
            .and_then(|code| u8::try_from(code).ok())
            .unwrap_or(1))
    }
}

fn theme_preference() -> String {
    let raw = std::fs::read_to_string(vis_home().join("tui/config.json"))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok());
    raw.as_ref()
        .and_then(|prefs| prefs["theme_name"].as_str())
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or(AUTO_ID)
        .into()
}

async fn run(opts: Options, target: Target) -> Result<u8> {
    let log = diagnostic::Log::open(opts.debug);
    log.note("Start terminal client");
    // Install signal handlers before taking ownership of the terminal.
    let mut signals = Signals::new()?;
    let (surface, mut tty) = terminal::Surface::enter()?;
    let mut app = App::new(Some(theme_preference()));
    let auto = Theme::follows_system(app.theme_id.as_deref());
    let report = terminal::probe_theme(&mut tty).unwrap_or(None);
    let background_polled = matches!(report, Some(Report::Background(_)));
    if let Some(report) = report {
        app.update(Message::Scheme(report.scheme()));
    }
    terminal::set_theme(&mut tty, app.theme(), auto, background_polled)?;
    terminal::paint(&mut tty, |frame| view::draw(frame, &app))?;

    let (message_out, mut messages) = mpsc::channel(32);
    let (requests, requests_in) = mpsc::channel(16);
    let (stop, shutdown) = oneshot::channel();
    let worker = tokio::spawn(network::run(
        target,
        opts.session_id,
        opts.continue_recent,
        message_out.clone(),
        requests_in,
        shutdown,
    ));
    let detector = if auto && report.is_none() {
        Some(tokio::spawn(async move {
            loop {
                if let Some(scheme) = system::detect(|key| std::env::var(key).ok()).await
                    && message_out.send(Message::Scheme(scheme)).await.is_err()
                {
                    break;
                }
                sleep(Duration::from_secs(3)).await;
            }
        }))
    } else {
        None
    };
    let mut input = EventStream::new();
    let result: Result<u8> = async {
        loop {
            let mut action = None;
            let message = tokio::select! {
                signal = signals.recv() => break Ok(signal),
                message = messages.recv(), if !messages.is_closed() => message,
                event = input.next() => match event {
                    Some(Ok(Event::Key(key))) if key.kind != KeyEventKind::Release => match (key.code, key.modifiers) {
                        (KeyCode::Char('q'), KeyModifiers::NONE) | (KeyCode::Char('c'), KeyModifiers::CONTROL) => break Ok(0),
                        (KeyCode::Esc, _) if app.opened.is_some() => Some(Message::ClosedSession),
                        (KeyCode::Esc, _) => break Ok(0),
                        (KeyCode::Up, _) => Some(Message::Move(-1)),
                        (KeyCode::Down, _) => Some(Message::Move(1)),
                        (KeyCode::Enter, _) if app.opened.is_none() => {
                            if let Some(session) = app.selected_session() { action = Some(network::Request::Open(session.id.clone())); }
                            None
                        },
                        (KeyCode::Char('r'), KeyModifiers::NONE) => { action = Some(network::Request::Refresh); None },
                        _ => None,
                    },
                    Some(Ok(Event::Resize(_, _))) => Some(Message::Resize),
                    Some(Ok(_)) => None,
                    Some(Err(error)) => break Err(error.into()),
                    None => break Ok(0),
                },
            };
            if let Some(action) = action { let _ = requests.try_send(action); }
            let old_theme = app.theme().name.as_str();
            let update = message.map_or_else(state::Update::default, |msg| app.reduce(msg));
            for effect in update.effects {
                if requests.send(network::Request::Effect(effect)).await.is_err() { break; }
            }
            if update.repaint {
                log.note("Update visible state");
                if old_theme != app.theme().name { terminal::set_theme(&mut tty, app.theme(), auto, background_polled)?; }
                terminal::paint(&mut tty, |frame| view::draw(frame, &app))?;
            }
        }
    }.await;
    drop(input);
    drop(tty);
    drop(surface);
    log.note("Restore terminal modes");
    if let Some(detector) = detector {
        detector.abort();
    }
    let _ = stop.send(());
    let _ = timeout(Duration::from_secs(3), worker).await;
    if matches!(result, Ok(0))
        && let Some(session) = &app.opened
    {
        print!(
            "\rResume with:\nvis-agent tui --session-id {}\n",
            session.id
        );
    }
    result
}

#[cfg(unix)]
struct Signals(
    tokio::signal::unix::Signal,
    tokio::signal::unix::Signal,
    tokio::signal::unix::Signal,
);
#[cfg(not(unix))]
struct Signals;

impl Signals {
    #[cfg(unix)]
    fn new() -> io::Result<Self> {
        use tokio::signal::unix::{SignalKind, signal};
        Ok(Self(
            signal(SignalKind::interrupt())?,
            signal(SignalKind::terminate())?,
            signal(SignalKind::hangup())?,
        ))
    }
    #[cfg(not(unix))]
    fn new() -> io::Result<Self> {
        Ok(Self)
    }
    #[cfg(unix)]
    async fn recv(&mut self) -> u8 {
        tokio::select! { _ = self.0.recv() => 130, _ = self.1.recv() => 143, _ = self.2.recv() => 129 }
    }
    #[cfg(not(unix))]
    async fn recv(&mut self) -> u8 {
        let _ = tokio::signal::ctrl_c().await;
        130
    }
}
