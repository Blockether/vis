use crate::Options;
use vis_cli::{Arguments, Globals, Output};

pub(crate) fn execute(path: &[&str], globals: &Globals, args: &Arguments) -> Option<Output> {
    match path {
        ["speech", "models", "licenses"] => Some(Output::stdout(vis_inference::speech_licenses(
            args.flag("markdown"),
        ))),
        ["decisions", "models", "download"] => Some(
            (|| {
                let home = Options::new(globals, args)?.home;
                let id = args.value("model").unwrap_or("d3-edge");
                let path = vis_inference::install_decision(&home, id, args.flag("accept-license"))
                    .map_err(std::io::Error::other)?;
                Ok::<_, std::io::Error>(Output::stdout(format!("int8: {}\n", path.display())))
            })()
            .unwrap_or_else(Output::user_error),
        ),
        _ => None,
    }
}
