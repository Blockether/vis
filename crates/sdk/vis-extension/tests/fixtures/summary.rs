//! A standalone worker. Chart bytes are inline; publishing is the host's job.
use serde::{Deserialize, Serialize};
use std::fmt::Write;
use vis_extension::{CallContext, Error, Extension, ExtensionArgs, Result, schemars, tool};

#[derive(Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct Dataset {
    values: Vec<i32>,
}

#[derive(Serialize, schemars::JsonSchema)]
#[schemars(crate = "::vis_extension::schemars")]
struct Chart {
    filename: String,
    media_type: String,
    content: String,
}

#[derive(Serialize, schemars::JsonSchema)]
#[schemars(crate = "::vis_extension::schemars")]
struct Summary {
    count: usize,
    min: i32,
    max: i32,
    sum: i64,
    chart: Chart,
}

#[tool(label = "Summarize up to 256 integers and plot them in input order")]
#[expect(
    clippy::unused_async,
    reason = "The worker computes the result without host services."
)]
async fn summarize(cx: &CallContext, args: Dataset) -> Result<Summary> {
    cx.check_cancelled()?;
    let values = args.values;
    if !(1..=256).contains(&values.len()) {
        return Err(Error::BadArguments);
    }
    let min = *values.iter().min().ok_or(Error::BadArguments)?;
    let max = *values.iter().max().ok_or(Error::BadArguments)?;
    let scale = i64::from(min).abs().max(i64::from(max).abs()).max(1);
    let mut content = format!(
        r#"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {} 100"><path d="M0 50H{}" stroke="gray"/>"#,
        values.len() * 10,
        values.len() * 10
    );
    for (index, value) in values.iter().enumerate() {
        let height = i64::from(*value) * 50 / scale;
        write!(
            content,
            r#"<rect x="{}" y="{}" width="8" height="{}"/>"#,
            index * 10 + 1,
            50 - height.max(0),
            height.abs()
        )
        .map_err(|_| Error::InvalidResult)?;
    }
    content.push_str("</svg>");
    Ok(Summary {
        count: values.len(),
        min,
        max,
        sum: values.into_iter().map(i64::from).sum(),
        chart: Chart {
            filename: "summary.svg".into(),
            media_type: "image/svg+xml".into(),
            content,
        },
    })
}

pub(super) fn worker() -> Extension {
    Extension::new().tool(summarize)
}
