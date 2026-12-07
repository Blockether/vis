use crate::{Options, argument};
use vis_cli::{Arguments, Globals, Output};
use vis_core::ports::Precision;

pub(crate) fn execute(path: &[&str], globals: &Globals, args: &Arguments) -> Option<Output> {
    match path {
        ["speech", "models", "licenses"] => Some(Output::stdout(
            vis_inference_native::speech_licenses(args.flag("markdown")),
        )),
        ["decisions", "models", "download"] => Some(
            (|| {
                let home = Options::new(globals, args)?.home;
                let id = args
                    .value("model")
                    .ok_or_else(|| argument("Specify a model"))?;
                let configured = std::env::var("VIS_DECISION_PRECISION").ok();
                let precision = match args
                    .value("precision")
                    .or(configured.as_deref())
                    .unwrap_or("fp32")
                {
                    "fp32" => Precision::Fp32,
                    "int8" => Precision::Int8,
                    _ => return Err(argument("Unknown decision precision")),
                };
                use std::fmt::Write;
                let training = args.flag("training");
                let mut out = String::new();
                for (kind, path) in
                    vis_inference_native::install_decision(&home, id, precision, training)?
                {
                    let _ = writeln!(out, "{kind}: {}", path.display());
                }
                if training {
                    out.push_str("Training runtime: https://github.com/Blockether/vis-decisions\n");
                }
                Ok::<_, std::io::Error>(Output::stdout(out))
            })()
            .unwrap_or_else(Output::user_error),
        ),
        _ => None,
    }
}
