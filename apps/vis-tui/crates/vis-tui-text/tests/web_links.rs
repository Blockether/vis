use serde_json::Value;
use vis_tui_text::markdown::{Options, layout};

const CASES: &str = include_str!("../../../../../contract/fixtures/web-link-labels.json");

fn cases() -> Vec<Value> {
    serde_json::from_str::<Value>(CASES).unwrap()["cases"]
        .as_array()
        .unwrap()
        .clone()
}

#[test]
fn long_web_link_labels_follow_the_contract() {
    for case in cases() {
        let url = case["url"].as_str().unwrap();
        assert_eq!(
            vis_tui_text::web_link::long_label(url).as_deref(),
            case["shown"].as_str(),
            "{}",
            case["name"]
        );
    }
}

#[test]
fn a_long_link_shows_its_short_label_and_keeps_its_target() {
    for case in cases() {
        let url = case["url"].as_str().unwrap();
        if !url.starts_with("http") {
            continue;
        }
        let shown = case["shown"].as_str().unwrap_or(url);
        for text in [format!("See {url} now"), format!("See <{url}> now")] {
            let lines = layout(&text, 400, Options::default());
            assert_eq!(
                lines[0].text(),
                format!("See {shown} now"),
                "{}",
                case["name"]
            );
            let links = lines[0].links();
            assert_eq!(links.len(), 1, "{}", case["name"]);
            assert_eq!(&*links[0].url, url, "{}", case["name"]);
            assert_eq!(
                links[0].width,
                vis_tui_text::width(shown),
                "{}",
                case["name"]
            );
        }
    }
}
