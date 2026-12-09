use serde_json::Value;
use vis_tui_text::markdown::{Options, layout};

const CASES: &str = include_str!("../../../../../contract/fixtures/file-links.json");

fn cases() -> Vec<Value> {
    serde_json::from_str::<Value>(CASES).unwrap()["cases"]
        .as_array()
        .unwrap()
        .clone()
}

#[test]
fn file_link_labels_follow_the_contract() {
    for case in cases() {
        let (href, label) = (
            case["href"].as_str().unwrap(),
            case["label"].as_str().unwrap(),
        );
        assert_eq!(
            vis_tui_text::file_link::label(href, label).as_deref(),
            case["shown"].as_str(),
            "{}",
            case["name"]
        );
    }
}

#[test]
fn a_file_link_shows_its_short_label_and_keeps_its_target() {
    for case in cases() {
        let (href, label) = (
            case["href"].as_str().unwrap(),
            case["label"].as_str().unwrap(),
        );
        let text = format!("See [{label}](<{href}>) now.");
        let lines = layout(&text, 200, Options::default());
        let shown = case["shown"].as_str().unwrap_or(label.trim_matches('`'));
        assert_eq!(
            lines[0].text(),
            format!("See {shown} now."),
            "{}",
            case["name"]
        );
        let links = lines[0].links();
        assert_eq!(links.len(), 1, "{}", case["name"]);
        assert_eq!(&*links[0].url, href, "{}", case["name"]);
        assert_eq!(
            links[0].width,
            vis_tui_text::width(shown),
            "{}",
            case["name"]
        );
    }
}

#[test]
fn remote_paths_and_forge_links_keep_their_destinations() {
    for (href, label, shown) in [
        ("src/abcżółć.rs:42:5", "abcżółć.rs", "abcżółć.rs · L42"),
        ("file:///remote/a.rs#L42-L50", "a.rs", "a.rs · L42-50"),
        (
            "https://gitlab.com/team/sub/project/-/merge_requests/18",
            "https://gitlab.com/team/sub/project/-/merge_requests/18",
            "team/sub/project!18",
        ),
        (
            "https://github.com/org/repo/issues/12",
            "https://github.com/org/repo/issues/12",
            "org/repo#12",
        ),
        (
            "https://codeberg.org/org/repo/pulls/12",
            "https://codeberg.org/org/repo/pulls/12",
            "org/repo#12",
        ),
        (
            "https://bitbucket.org/org/repo/pull-requests/12",
            "https://bitbucket.org/org/repo/pull-requests/12",
            "org/repo#12",
        ),
        ("mailto:dev@example.com", "Email", "Email"),
    ] {
        let lines = layout(&format!("[{label}]({href})"), 100, Options::default());
        assert_eq!(lines[0].text(), shown);
        assert_eq!(lines[0].links()[0].url.as_ref(), href);
    }
}

#[test]
fn t3_application_addresses_are_plain_text() {
    for url in ["t3code://threads/remote/abc", "t3code-beta://new"] {
        let lines = layout(&format!("{url} [thread]({url})"), 100, Options::default());
        assert_eq!(lines[0].text(), format!("{url} thread"));
        assert!(lines[0].links().is_empty());
    }
}
