use crate::Options;
use vis_cli::{Arguments, Globals, Output};

pub(crate) fn execute(path: &[&str], globals: &Globals, args: &Arguments) -> Option<Output> {
    match path {
        ["speech", "models", "licenses"] => Some(Output::stdout(vis_inference::speech_licenses(
            args.flag("markdown"),
        ))),
        ["decisions", "models", "download"] => Some(
            (|| {
                let id = args.value("model").unwrap_or("d3-edge");
                let projector = args.flag("projector");
                if projector && id != "d3-edge" {
                    return Err(crate::argument("--projector can only be used with d3-edge"));
                }
                let home = Options::new(globals, args)?.home;
                let path = vis_inference::install_decision(&home, id, args.flag("accept-license"))
                    .map_err(std::io::Error::other)?;
                let mut out = format!("int8: {}\n", path.display());
                if projector {
                    let path = vis_inference::install_d3_projector(&home)
                        .map_err(std::io::Error::other)?;
                    use std::fmt::Write as _;
                    let _ = writeln!(out, "projector: {}", path.display());
                }
                Ok(Output::stdout(out))
            })()
            .unwrap_or_else(Output::user_error),
        ),
        _ => None,
    }
}
