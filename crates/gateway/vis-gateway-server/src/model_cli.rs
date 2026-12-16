use crate::{Options, argument};
use vis_cli::{Arguments, Globals, Output};

pub(crate) fn execute(path: &[&str], globals: &Globals, args: &Arguments) -> Option<Output> {
    match path {
        ["speech", "models", "licenses"] => Some(Output::stdout(vis_inference::speech_licenses(
            args.flag("markdown"),
        ))),
        ["decisions", "models", "download"] => Some(
            (|| {
                let home = Options::new(globals, args)?.home;
                let id = args
                    .value("model")
                    .ok_or_else(|| argument("Specify a model"))?;
                let path =
                    vis_inference::install_decision(&home, id).map_err(std::io::Error::other)?;
                Ok::<_, std::io::Error>(Output::stdout(format!("int8: {}\n", path.display())))
            })()
            .unwrap_or_else(Output::user_error),
        ),
        _ => None,
    }
}
