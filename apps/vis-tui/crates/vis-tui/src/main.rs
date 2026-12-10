use anyhow::Result;
use crossterm::event::{Event, KeyCode, KeyModifiers};
use std::{
    io::{self, Write},
    process::ExitCode,
    sync::{Arc, OnceLock},
    time::Duration,
};
use tokio::{
    sync::{mpsc, oneshot},
    time::{Instant, sleep, sleep_until, timeout},
};
use vis_tui::{
    cli::{self, Command, Options},
    clock::{self, now_ms as clock_ms},
    composer::clipboard::Clipboard,
    diagnostic,
    media::native::NativeGraphics,
    network,
    shell::{
        self, Effect as ShellEffect, ShellMsg, ShellState,
        compose::PasteIntake,
        layout::Slot,
        runtime::{Input as FeatureInput, Runtime},
    },
    state::{App, Message},
    terminal,
    transcript::TranscriptMsg,
    view, voice,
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

fn detect_system_theme(messages: mpsc::Sender<Message>) -> tokio::task::JoinHandle<()> {
    tokio::spawn(async move {
        loop {
            if let Some(scheme) = system::detect(|key| std::env::var(key).ok()).await
                && messages.send(Message::Scheme(scheme)).await.is_err()
            {
                break;
            }
            sleep(Duration::from_secs(3)).await;
        }
    })
}

async fn run(opts: Options, target: Target) -> Result<u8> {
    let log = diagnostic::Log::open(opts.debug);
    log.note("Start terminal client");
    // Install signal handlers before taking ownership of the terminal.
    let mut signals = Signals::new()?;
    let (surface, mut tty) = terminal::Surface::enter()?;
    let mut app = App::new(Some(theme_preference()));
    let mut auto = Theme::follows_system(app.theme_id.as_deref());
    let mut input = terminal::Input::new()?;
    let mut native = NativeGraphics::new(terminal::image_protocol());
    let graphics = native.enabled();
    let mut reports = terminal::CellReports::default();
    let mut cell = vis_tui::media::terminal_image::Pixels::default();
    let mut host = ShellState::default();
    let mut runtime = Runtime::default();
    runtime.last_limits = shell::last_limits::LastLimits::open(&target);
    let full_frame = terminal::force_full_frame();
    runtime.set_launch(opts.launch.clone());
    if runtime.last_limits.report(None).is_some() {
        paint(
            &mut tty,
            &app,
            &mut host,
            &mut runtime,
            full_frame,
            clock_ms(),
        )?;
    }
    let (message_out, mut messages) = mpsc::channel(32);
    let (requests, requests_in) = mpsc::channel(16);
    let (reply_out, mut feature_replies) = mpsc::channel(16);
    let explicit_or_recent = opts.session_id.is_some() || opts.continue_recent;
    let mut resume_picker = !explicit_or_recent && opts.resume;
    // Text typed before the requested session opens goes to that session.
    let mut startup_input = terminal::StartupInput::new(explicit_or_recent);
    let auto_create = !explicit_or_recent;
    let (stop, shutdown) = oneshot::channel();
    let client = Arc::new(OnceLock::new());
    let worker = tokio::spawn(network::run(
        target,
        Arc::clone(&client),
        network::Startup {
            open: opts.session_id,
            recent: opts.continue_recent,
            launch: opts.launch,
        },
        message_out.clone(),
        requests_in,
        shutdown,
    ));
    let mut report =
        terminal::probe_theme(&mut tty, &mut input, graphics, &mut reports, &mut cell).await?;
    let mut background_polled = matches!(report, Some(Report::Background(_)));
    if let Some(report) = report {
        app.update(Message::Scheme(report.scheme()));
    }
    terminal::set_report_mode(&mut tty, auto)?;
    terminal::set_theme(&mut tty, app.theme(), auto, background_polled)?;
    runtime.cell_size = cell;
    runtime.native_images = graphics;
    let mut clipboard = Clipboard::default();
    let mut paste_intake = PasteIntake::default();
    let mut painted_ms = clock_ms();
    paint(
        &mut tty,
        &app,
        &mut host,
        &mut runtime,
        full_frame,
        painted_ms,
    )?;
    clock::painted(painted_ms)?;

    let mut detector = if auto && report.is_none() {
        Some(detect_system_theme(message_out.clone()))
    } else {
        None
    };
    let mut theme_poll = tokio::time::interval(Duration::from_secs(3));
    theme_poll.tick().await;
    let test_clock = clock::test_enabled();
    let mut test_ticks = tokio::time::interval(Duration::from_millis(32));
    test_ticks.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    let mut painted_at = Instant::now();
    let mut scroll_at = painted_at;
    let mut measure_at = painted_at;
    // A repaint waits while more input is ready, so a burst of keys paints one frame.
    let mut deferred: Option<Instant> = None;
    // The top dialog at the last paint. Keys use the layout of the last paint, so a frame
    // that opens or closes a dialog is not held back.
    let mut painted_modal: Option<String> = None;
    let result: Result<(u8, Option<String>)> = async {
        loop {
            let mut action = None;
            let mut features = Vec::new();
            let mut transcript_scroll = false;
            let mut inputs = Vec::new();
            let mut repaint = false;
            let mut sync_theme = false;
            if startup_input.holding() {
                startup_input.release(app.active_session().is_some() || app.startup_failed(), &mut input);
            }
            let sid = app.active_session().map(|session| session.id.as_str());
            let scrolling = sid.and_then(|id| runtime.transcript.get(id)).is_some_and(|state| state.scroll.animating(state.bottom()));
            let measuring = sid.and_then(|id| runtime.transcript.get(id)).is_some_and(|state| state.measuring());
            let now = clock_ms();
            let at = Instant::now();
            // Use the last paint to allow a final frame if a scene just stopped moving.
            let (live_moves, team_moves) = sid.filter(|_| !test_clock).map_or((false, false), |id| {
                runtime.visible_motion(id, painted_ms)
            });
            let turn_moves = !test_clock
                && !runtime.dialogs.is_active()
                && app.active_session().is_some_and(|session| session.is_loading());
            let paint_delay = if test_clock {
                None
            } else if runtime.team.notifications.is_timed() {
                Some(32)
            } else if turn_moves || live_moves {
                // Match the reference live redraw cadence and use its wall-clock frame index.
                Some(80)
            } else if team_moves {
                Some(1000)
            } else {
                None
            };
            let app_due = app.next_tick_ms(now);
            let sidebar_due = runtime.sidebar_deadline(&app, now);
            let at_clock = |due: u64| {
                (!test_clock || due <= now).then(|| at + Duration::from_millis(due.saturating_sub(now)))
            };
            let message = tokio::select! {
                _ = native.ready(), if native.preparing() => { repaint = true; None }
                _ = wait_until(deferred.map(|at| at + INPUT_BURST)) => {
                    repaint = true;
                    None
                }
                _ = wait_until(paint_delay.map(|ms| painted_at + Duration::from_millis(ms))) => {
                    repaint = true;
                    None
                }
                _ = sleep_until(measure_at), if (measuring || scrolling) && !test_clock => {
                    measure_at = Instant::now() + Duration::from_millis(12);
                    if let Some(state) = sid.and_then(|id| runtime.transcript.get_mut(id)) {
                        if scrolling {
                            state.prefetch();
                            continue;
                        }
                        state.warm();
                        transcript_scroll = true;
                        repaint = true;
                    }
                    None
                }
                _ = sleep_until(scroll_at), if scrolling && !test_clock => {
                    scroll_at = Instant::now() + Duration::from_millis(32);
                    if let Some(sid) = sid {
                        let change = runtime.apply_transcript(sid, TranscriptMsg::Tick);
                        inputs.extend(change.messages);
                        features.extend(change.requests);
                        transcript_scroll = true;
                        repaint = true;
                    }
                    None
                }
                _ = test_ticks.tick(), if test_clock => {
                    repaint = clock_ms() != painted_ms;
                    if scrolling && let Some(sid) = sid {
                        runtime.apply_transcript(sid, TranscriptMsg::Tick);
                        repaint = true;
                    }
                    if !repaint { continue; }
                    None
                }
                _ = wait_until(app_due.and_then(at_clock)) => Some(Message::Tick(clock_ms())),
                _ = wait_until(sidebar_due.and_then(at_clock)) => {
                    let change = runtime.fleet_sidebar_tick(&app, clock_ms());
                    features.extend(change.requests);
                    repaint |= change.repaint;
                    None
                }
                _ = wait_until(runtime.task_log_deadline().map(Instant::from_std)) => {
                    features.extend(runtime.poll_task_log(false));
                    None
                }
                signal = signals.recv() => break Ok((signal, None)),
                _ = theme_poll.tick(), if auto && !matches!(report, Some(Report::Dsr(_))) => {
                    terminal::query_background(&mut tty)?;
                    None
                },
                Some(reply) = feature_replies.recv() => {
                    let now = clock_ms();
                    runtime.sample_clock(now);
                    if let network::FeatureReply::Settings(Ok(
                        vis_tui::settings::runtime::Reply::PreferenceSaved { theme: Some(theme) },
                    )) = &reply
                        && app.theme_id.as_ref() != Some(theme)
                    {
                        app.theme_id = Some(theme.clone());
                        let follows_system = Theme::follows_system(app.theme_id.as_deref());
                        if auto != follows_system {
                            auto = follows_system;
                            terminal::set_report_mode(&mut tty, auto)?;
                            if let Some(detector) = detector.take() {
                                detector.abort();
                            }
                            if auto && report.is_none() {
                                detector = Some(detect_system_theme(message_out.clone()));
                            }
                        }
                        sync_theme = true;
                        repaint = true;
                    }
                    let change = runtime.feature_reply(&app, reply, now);
                    if let Some(text) = change.copy { copy_to_terminal(&mut clipboard, tty.backend_mut(), &text, &log).await; }
                    inputs.extend(change.messages);
                    features.extend(change.requests);
                    if let Some(id) = change.open {
                        action = Some(network::Request::Open(id));
                    }
                    repaint |= change.repaint;
                    None
                }
                message = messages.recv(), if !messages.is_closed() => match message {
                    Some(Message::Scheme(_)) if !auto || report.is_some() => None,
                    Some(Message::FleetGap) => {
                        let change = runtime.fleet_gap();
                        features.extend(change.requests);
                        repaint |= change.repaint;
                        None
                    }
                    Some(Message::SettingsChanged) => {
                        if runtime.settings.is_open() {
                            let change = runtime.settings_input(vis_tui::settings::SettingsMsg::Reload);
                            features.extend(change.requests);
                            repaint |= change.repaint;
                        }
                        None
                    }
                    Some(Message::LaunchError(error)) => break Ok((2, Some(error))),
                    Some(Message::CreateStartupSession) if !runtime.attempted_startup => {
                        runtime.attempted_startup = true;
                        features.push(network::Feature::CreateSession);
                        None
                    }
                    // A launch without a saved session starts a new one at once, as the building tab shows.
                    Some(Message::Sessions(_)) if auto_create && !runtime.attempted_startup => {
                        runtime.attempted_startup = true;
                        features.push(network::Feature::CreateSession);
                        message
                    }
                    message => message,
                },
                event = input.next() => {
                    runtime.sample_clock(clock_ms());
                    let event = match event? {
                        Some(terminal::InputEvent::Terminal(event)) => match startup_input.hold(event) {
                            Some(event) => Some(terminal::InputEvent::Terminal(event)),
                            None => continue,
                        },
                        event => event,
                    };
                    match event.map(|event| match event {
                    terminal::InputEvent::Terminal(event) if !runtime.dialogs.top().is_some_and(|modal| modal.id == vis_tui::navigator::modal::BROWSER_ID) => (terminal::InputEvent::Terminal(terminal::normalize_abort(event)), 1),
                    terminal::InputEvent::Wheel(mouse, count) => (terminal::InputEvent::Terminal(Event::Mouse(mouse)), count),
                    event => (event, 1),
                }) {
                    None => break Ok((0, None)),
                    Some((terminal::InputEvent::Window(kind, value), _)) => {
                        if let Some(size) = reports.report(kind, value) {
                            repaint |= runtime.cell_size != size;
                            runtime.cell_size = size;
                        }
                        None
                    }
                    Some((terminal::InputEvent::Width(_), _)) => None,
                    Some((terminal::InputEvent::Scheme(new), _)) => {
                        if auto && (!matches!(report, Some(Report::Dsr(_))) || matches!(new, Report::Dsr(_))) {
                            // The reference keeps the default colors once it starts polling.
                            if matches!(new, Report::Background(_)) && !background_polled {
                                background_polled = true;
                                sync_theme = true;
                            }
                            report = Some(new);
                            if let Some(detector) = detector.take() {
                                detector.abort();
                            }
                            Some(Message::Scheme(new.scheme()))
                        } else { None }
                    }
                    Some((terminal::InputEvent::Wheel(..), _)) => unreachable!(),
                    Some((terminal::InputEvent::Terminal(event), wheel_count)) => if let Some(picks) = voice::recording_input(
                        &mut runtime.dialogs,
                        host.frame.dialog,
                        &event,
                        || runtime.prompt.editor.keymap().chord("play-recording").unwrap_or_default(),
                    ) {
                        inputs.extend(picks.into_iter().map(Message::Voice));
                        repaint = true;
                        None
                    } else if let Some(change) = runtime.background_event(&event) {
                        features.extend(change.requests);
                        inputs.extend(change.messages);
                        if let Some(id) = change.open { action = Some(network::Request::Open(id)); }
                        repaint |= change.repaint;
                        None
                    } else {
                        let effects = shell::update(&mut host, ShellMsg::Input(event));
                        let mut message = None;
                        for effect in effects {
                            match effect {
                                ShellEffect::Resize => message = Some(Message::Resize),
                                ShellEffect::Repaint => repaint = true,
                                effect => {
                                    let mut change = match effect {
                                        ShellEffect::Activate(hit) => runtime.click(&app, hit, clock_ms()),
                                        ShellEffect::Input(Slot::Overlay, event) => {
                                            runtime.overlay_input_counted(event, wheel_count, clock_ms())
                                        },
                                        ShellEffect::Input(slot, event) => {
                                            if let Some(change) = runtime.detail_label_input(&app, &event, clock_ms()) {
                                                change
                                            } else if let (Slot::Transcript, Event::Mouse(mouse), Some(sid)) = (slot, &event, sid)
                                                && matches!(mouse.kind, crossterm::event::MouseEventKind::Drag(_) | crossterm::event::MouseEventKind::Up(_))
                                                && (host.frame.layout.at(ratatui::layout::Position::new(mouse.column, mouse.row)) != Some(slot))
                                            {
                                                transcript_scroll = matches!(mouse.kind, crossterm::event::MouseEventKind::Drag(_));
                                                runtime.transcript_mouse(sid, host.frame.layout.area(slot), *mouse, wheel_count)
                                            } else if let Some(change) = runtime.dock_event(&app, slot, &event, wheel_count) {
                                                change
                                            } else if let Some(change) = sid.and_then(|sid| runtime.live_event(sid, slot, &event, wheel_count)) {
                                                change
                                            } else if slot == Slot::Sidebar && !runtime.prompt.prefix_input(&event) {
                                                use vis_tui::navigator::NavigatorMsg;
                                                let area = host.frame.layout.area(slot);
                                                runtime.navigator.focused = host.focus == shell::Focus::Sidebar;
                                                let is_key = matches!(event, Event::Key(_));
                                                let change = match event {
                                                    Event::Key(key) => runtime.navigator_input(NavigatorMsg::Key(key, area.height)),
                                                    Event::Mouse(mouse) => {
                                                        let mut change = FeatureInput::default();
                                                        for _ in 0..wheel_count {
                                                            change.merge(runtime.navigator_input(NavigatorMsg::Pointer(mouse, area)));
                                                        }
                                                        change
                                                    },
                                                    Event::Paste(text) => runtime.navigator_input(NavigatorMsg::Paste(text, area.height)),
                                                    _ => FeatureInput::default(),
                                                };
                                                if !runtime.navigator.focused || (is_key && change.open.is_some()) {
                                                    host.focus = shell::Focus::Chat;
                                                }
                                                change
                                            } else if let Some(change) = sid.and_then(|sid| runtime.find_input(sid, &event)) {
                                                change
                                            } else if let (Slot::Transcript, Event::Mouse(mouse), Some(sid)) = (slot, &event, sid) {
                                                use crossterm::event::MouseEventKind;
                                                transcript_scroll = matches!(mouse.kind, MouseEventKind::ScrollUp | MouseEventKind::ScrollDown | MouseEventKind::Drag(_));
                                                runtime.transcript_mouse(sid, host.frame.layout.area(slot), *mouse, wheel_count)
                                            } else if slot == Slot::Composer && let Some(queue) = {
                                                let (queue, blur) = runtime.queue_event(&app, &event, clock_ms());
                                                inputs.extend(blur);
                                                queue
                                            } {
                                                queue
                                            } else if (slot == Slot::Composer || matches!(slot, Slot::Sidebar | Slot::Panel) && runtime.prompt.prefix_input(&event))
                                                && ((!host.session_picker && runtime.prompt.accepts(&event)) || runtime.prompt.editor.prefix_group().is_some())
                                                && matches!(event, Event::Key(_) | Event::Paste(_))
                                            {
                                                let now = clock_ms();
                                                let admission = match &event {
                                                    Event::Paste(text) if sid.is_some() => paste_intake.admit(
                                                        client.get().map(Arc::as_ref), text,
                                                        &runtime.prompt.editor.attachments,
                                                    ).await,
                                                    _ => None,
                                                };
                                                let result = if let Some(admission) = admission {
                                                    if !admission.rejected.is_empty() {
                                                        use vis_tui::agent_team::notifications::{Level, Notice};
                                                        runtime.team.notifications.push(Notice {
                                                            id: format!("paste-{now}"),
                                                            text: admission.rejected.join("; "),
                                                            session_id: sid.map(str::to_owned),
                                                            level: Level::Warn,
                                                            ttl_ms: Some(Level::Warn.ttl()),
                                                            ..Notice::default()
                                                        }, now as i64);
                                                    }
                                                    runtime.prompt.add_files(admission.added, now)
                                                } else {
                                                    runtime.prompt.input(event, now)
                                                };
                                                if result.quit { return Ok((0, None)); }
                                                let mut change = result.agent_row.map_or_else(FeatureInput::default, |row| runtime.open_agent(&app, row));
                                                change.messages.extend(result.messages);
                                                if let Some(id) = result.inspect_attachment {
                                                    change.merge(runtime.open_staged_attachment(&id));
                                                }
                                                if result.local_route {
                                                    runtime.local_command_session = sid.map(str::to_owned)
                                                        .or_else(|| Some(app.local_tab()?.key.clone()));
                                                }
                                                change.repaint = true;
                                                if let Some(seed) = result.new_session_seed {
                                                    change.merge(runtime.new_session_here(&app, Some(seed), now));
                                                } else if let Some(action) = result.action {
                                                    change.merge(runtime.composer_action(sid, action, !result.local_route, now));
                                                }
                                                change
                                            } else {
                                                if let Event::Key(key) = event {
                                                    match (key.code, key.modifiers) {
                                                        (KeyCode::Char('q'), KeyModifiers::NONE) | (KeyCode::Char('c'), KeyModifiers::CONTROL) => return Ok((0, None)),
                                                        (KeyCode::Esc, _) if host.session_picker => { host.session_picker = false; repaint = true; },
                                                        (KeyCode::Esc, _) => return Ok((0, None)),
                                                        (KeyCode::Up, _) => message = Some(Message::Move(-1)),
                                                        (KeyCode::Down, _) => message = Some(Message::Move(1)),
                                                        (KeyCode::Enter, _) if app.opened.is_none() || host.session_picker => {
                                                            if let Some(session) = app.selected_session() {
                                                                action = Some(network::Request::Open(session.id.clone()));
                                                                host.session_picker = false;
                                                                repaint = true;
                                                            }
                                                        },
                                                        (KeyCode::Char('r'), KeyModifiers::NONE) => action = Some(network::Request::Refresh),
                                                        _ => {},
                                                    }
                                                }
                                                FeatureInput::default()
                                            }
                                        }
                                        _ => unreachable!(),
                                    };
                                    if let Some(command) = change.sidebar_command.take() {
                                        change.merge(runtime.sidebar_menu_command(&mut host, command));
                                    }
                                    if let Some((verb, from_key)) = change.command.take() {
                                        let binding = runtime.prompt.editor.keymap().chord(&verb).unwrap_or_default();
                                        if let Some(message) = app.voice_action(&verb, &binding) {
                                            inputs.push(Message::Voice(message));
                                        }
                                        let outcome = runtime.command(&app, &mut host, &verb, from_key);
                                        change.merge(outcome);
                                    }
                                    if let Some(focus) = change.focus { host.focus = focus; }
                                    if let Some(id) = change.open { action = Some(network::Request::Open(id)); }
                                    if let Some(text) = change.copy {
                                        copy_to_terminal(&mut clipboard, tty.backend_mut(), &text, &log).await;
                                    }
                                    features.extend(change.requests);
                                    inputs.extend(change.messages);
                                    repaint |= change.repaint;
                                }
                            }
                        }
                        message
                    }
                    }
                },
            };
            if let Some(action) = action { let _ = requests.try_send(action); }
            let startup_bound = resume_picker
                && inputs.iter().chain(&message).any(|msg| matches!(msg, Message::OpenedAt { .. }));
            for feature in features {
                if requests.send(network::Request::Feature(feature, reply_out.clone())).await.is_err() { break; }
            }
            let scroll_only = transcript_scroll && inputs.is_empty() && message.is_none();
            let old_theme = app.theme().name.as_str();
            for message in inputs.into_iter().chain(message) {
                let limits_provider = match &message {
                    Message::Response { id, request: vis_tui::state::SessionRequest::ProviderLimits {provider, ..}, result: Ok(_), .. }
                        if app.active_session().is_some_and(|s| s.id == *id) => Some(provider.clone()),
                    _ => None,
                };
                let update = app.reduce_at(message, Some(clock_ms()));
                if let Some(provider) = limits_provider
                    && let Some(report) = app.active_session().and_then(|s| s.provider_limits.get(&provider))
                {
                    runtime.last_limits.remember(&provider, report);
                }
                repaint |= update.repaint;
                for effect in update.effects {
                    if requests.send(network::Request::Effect(effect)).await.is_err() { break; }
                }
                for effect in update.voice {
                    if requests.send(network::Request::Voice(effect)).await.is_err() { break; }
                }
            }
            if startup_bound {
                resume_picker = false;
                if runtime.dialogs.top().is_none() {
                    let outcome = runtime.open_browser(&app);
                    repaint |= outcome.repaint;
                    for feature in outcome.requests {
                        if requests.send(network::Request::Feature(feature, reply_out.clone())).await.is_err() { break; }
                    }
                }
            }
            repaint |= voice::sync_recording_modal(&mut runtime.dialogs, app.voice.picker());
            // The state and the terminal must use the same sample for this frame.
            let now = clock_ms();
            repaint |= runtime.team.notifications.has_expired(now as i64);
            let shell_update = runtime.sync_frame(&app, now, !scroll_only);
            for feature in shell_update.requests {
                if requests.send(network::Request::Feature(feature, reply_out.clone())).await.is_err() { break; }
            }
            for message in shell_update.messages {
                let update = app.reduce(message);
                repaint |= update.repaint;
                for effect in update.effects {
                    if requests.send(network::Request::Effect(effect)).await.is_err() { break; }
                }
            }
            if sync_theme || old_theme != app.theme().name {
                terminal::set_theme(&mut tty, app.theme(), auto, background_polled)?;
            }
            let since = deferred.take();
            repaint |= since.is_some();
            let modal = runtime.dialogs.top().map(|modal| modal.id.as_str());
            if repaint
                && modal == painted_modal.as_deref()
                && since.is_none_or(|at| at.elapsed() < INPUT_BURST)
                && input.ready()
            {
                deferred = Some(since.unwrap_or_else(Instant::now));
                repaint = false;
            }
            if repaint {
                log.detail("Update visible state");
                if !paint(&mut tty, &app, &mut host, &mut runtime, full_frame, now)? {
                    deferred = Some(Instant::now());
                    continue;
                }
                painted_at = Instant::now();
                painted_modal = runtime.dialogs.top().map(|modal| modal.id.clone());
                if let Some(session) = app.active_session()
                    && let Some(state) = runtime.transcript.get_mut(&session.id)
                    && let Some(picture) = state.next_visible_picture(session)
                {
                    let _ = requests.send(network::Request::Feature(
                        network::Feature::LoadSavedPicture(picture), reply_out.clone(),
                    )).await;
                }
                if graphics {
                    if let Some(gallery) = runtime.gallery.as_ref().filter(|_| {
                        runtime.dialogs.top().is_some_and(|modal| modal.id == vis_tui::media::gallery::ID)
                    }) {
                        native.paint_gallery(tty.backend_mut(), gallery, runtime.cell_size)?;
                    } else if runtime.dialogs.is_active() {
                        native.hide_for_modal(tty.backend_mut())?;
                    } else {
                        let (scope, images) = view::native_images(&app, &host, &runtime);
                        native.paint(tty.backend_mut(), scope, images, runtime.cell_size)?;
                    }
                }
                if let Some(session) = app.active_session()
                    && let Some(state) = runtime.transcript.get_mut(&session.id)
                    && let Some(picture) = state.next_visible_picture(session)
                {
                    let _ = requests.send(network::Request::Feature(
                        network::Feature::LoadSavedPicture(picture), reply_out.clone(),
                    )).await;
                }
                if now != painted_ms {
                    painted_ms = now;
                    clock::painted(now)?;
                }
            }
        }
    }.await;
    drop(input);
    drop(native);
    drop(tty);
    drop(surface);
    log.note("Restore terminal modes");
    if let Some(detector) = detector {
        detector.abort();
    }
    let _ = stop.send(());
    let _ = timeout(Duration::from_secs(3), worker).await;
    let (code, error) = result?;
    if let Some(error) = error {
        println!("vis-agent: {error}");
    }
    if code == 0
        && let Some(session) = &app.opened
    {
        print!(
            "\rResume with:\nvis-agent tui --session-id {}\n",
            session.id
        );
    }
    Ok(code)
}

async fn wait_until(due: Option<Instant>) {
    if let Some(due) = due {
        sleep_until(due).await;
    } else {
        std::future::pending().await
    }
}

/// The longest time that ready input can hold back a frame.
const INPUT_BURST: Duration = Duration::from_millis(50);

fn paint(
    tty: &mut terminal::Tui,
    app: &App,
    host: &mut ShellState,
    runtime: &mut Runtime,
    full_frame: bool,
    now_ms: u64,
) -> io::Result<bool> {
    let mut meta = None;
    let sent = terminal::paint(tty, full_frame, |frame| {
        meta = Some(view::draw(frame, app, host, runtime, now_ms));
    })?;
    if sent && let Some(meta) = meta {
        shell::update(host, ShellMsg::Painted(meta));
    }
    Ok(sent)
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

async fn copy_to_terminal(
    clipboard: &mut Clipboard,
    out: &mut impl Write,
    text: &str,
    log: &diagnostic::Log,
) {
    if clipboard.copy(out, text).await.is_err() {
        log.note("Could not write to the clipboard");
    } else if clipboard.large_fallback(text) {
        log.note("Large OSC 52 copy: the terminal may truncate the clipboard data");
    }
}
