use crate::Options;
use std::{fmt::Write as _, io};
use vis_cli::{Arguments, Globals, Name, Output};

pub(crate) fn licenses(args: &Arguments) -> Output {
    Output::stdout(vis_inference::speech_licenses(args.flag(Name::Markdown)))
}

pub(crate) fn download_decision(globals: &Globals, args: &Arguments) -> Output {
    install(globals, args).unwrap_or_else(Output::user_error)
}

fn install(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let id = args.value(Name::Model).unwrap_or("d3-edge");
    let projector = args.flag(Name::Projector);
    if projector && id != "d3-edge" {
        return Err(crate::argument("--projector can only be used with d3-edge"));
    }
    let home = Options::new(globals, args)?.home;
    let path = vis_inference::install_decision(&home, id, args.flag(Name::AcceptLicense))
        .map_err(io::Error::other)?;
    let mut out = format!("int8: {}\n", path.display());
    if projector {
        let path = vis_inference::install_d3_projector(&home).map_err(io::Error::other)?;
        let _ = writeln!(out, "projector: {}", path.display());
    }
    Ok(Output::stdout(out))
}
