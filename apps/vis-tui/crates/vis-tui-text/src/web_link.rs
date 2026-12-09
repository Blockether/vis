//! Links in transcript prose.
pub(crate) fn scheme(s: &str) -> Option<usize> {
    ["http://", "https://", "file:///", "mailto:"]
        .into_iter()
        .find(|p| s.get(..p.len()).is_some_and(|s| s.eq_ignore_ascii_case(p)))
        .map(str::len)
}

fn trim_url(mut s: &str) -> &str {
    while let Some(c) = s.chars().next_back() {
        let open = match c {
            ')' => Some('('),
            ']' => Some('['),
            '}' => Some('{'),
            _ => None,
        };
        if ".,:;!?\'\"*_~".contains(c)
            || open.is_some_and(|o| s.matches(c).count() > s.matches(o).count())
        {
            s = &s[..s.len() - c.len_utf8()];
        } else {
            break;
        }
    }
    s
}

pub fn bare_links(text: &str) -> Vec<(usize, &str)> {
    let mut out = Vec::new();
    let mut from = 0;
    if !text.contains(':') {
        return out;
    }
    for (at, _) in text.char_indices() {
        if at < from
            || at != 0
                && (text.as_bytes()[at - 1].is_ascii_alphanumeric()
                    || text.as_bytes()[at - 1] == b'_')
        {
            continue;
        }
        let rest = &text[at..];
        let Some(prefix) = scheme(rest) else { continue };
        let len = rest
            .find(|c: char| c.is_whitespace() || c == '\u{feff}' || "<>\"`".contains(c))
            .unwrap_or(rest.len());
        let url = trim_url(&rest[..len]);
        if url.len() > prefix {
            out.push((at, url));
            // The matcher takes one non-word as look-behind.
            from = at + len + 1;
        }
    }
    out
}

pub fn forge_label(href: &str, label: &str) -> Option<String> {
    let (scheme, address) = href.split_once("://")?;
    if !matches!(scheme, "http" | "https")
        || label.trim().trim_end_matches('/') != href.trim_end_matches('/')
            && label.trim().trim_end_matches('/') != address.trim_end_matches('/')
    {
        return None;
    }
    let (host, rest) = address.split_once('/')?;
    let (path, hash) = rest.split_once('#').unwrap_or((rest, ""));
    let path = path.split('?').next()?.trim_matches('/');
    let (repo, route) = match host.to_ascii_lowercase().as_str() {
        "gitlab.com" | "www.gitlab.com" => path.split_once("/-/").unwrap_or((path, "")),
        "github.com" | "www.github.com" | "bitbucket.org" | "codeberg.org" => {
            let at = path
                .match_indices('/')
                .nth(1)
                .map_or(path.len(), |(at, _)| at);
            (&path[..at], path[at..].trim_start_matches('/'))
        }
        _ => return None,
    };
    if repo.is_empty() {
        return None;
    }
    let repo = repo.trim_end_matches(".git");
    let mut parts = route.split('/');
    let section = parts.next()?;
    let id = parts.next().unwrap_or_default();
    Some(match section {
        "pull" | "pulls" | "pull-requests" | "issues" | "discussions" | "merge_requests"
            if !id.is_empty() && id.bytes().all(|c| c.is_ascii_digit()) =>
        {
            let mark = if section == "merge_requests" {
                '!'
            } else {
                '#'
            };
            format!("{repo}{mark}{id}")
        }
        "commit" | "commits"
            if (7..=40).contains(&id.len()) && id.bytes().all(|c| c.is_ascii_hexdigit()) =>
        {
            format!("{repo}@{}", &id[..7])
        }
        "releases" if id == "tag" => format!("{repo}@{}", parts.next()?),
        "compare" => format!("{repo}@{}", route.strip_prefix("compare/")?),
        "tree" => format!(
            "{}/{}",
            repo.rsplit('/').next()?,
            parts.collect::<Vec<_>>().join("/")
        ),
        "blob" => {
            let name = parts.next_back()?;
            let file = format!("{name}#{hash}");
            crate::file_link::label(&file, name).unwrap_or_else(|| name.into())
        }
        _ => repo.into(),
    })
}

/// A URL longer than this shows a short label.
pub const LONG_URL: usize = 48;

/// The short label of a long http(s) URL, or `None` when it stays whole
/// (contract `web-link-labels.json`).
pub fn long_label(url: &str) -> Option<String> {
    if url.chars().count() <= LONG_URL {
        return None;
    }
    if let Some(label) = forge_label(url, url) {
        return Some(label);
    }
    let (scheme, address) = url.split_once("://")?;
    if !scheme.eq_ignore_ascii_case("http") && !scheme.eq_ignore_ascii_case("https") {
        return None;
    }
    let cut = address.find(['?', '#']);
    let base = cut.map_or(address, |at| &address[..at]);
    let base = if base
        .get(..4)
        .is_some_and(|w| w.eq_ignore_ascii_case("www."))
    {
        &base[4..]
    } else {
        base
    };
    let base = base.trim_end_matches('/');
    let mark = cut.map_or(String::new(), |at| format!("{}…", &address[at..=at]));
    let mut shown = format!("{base}{mark}");
    if shown.chars().count() > LONG_URL {
        let parts: Vec<&str> = base.split('/').collect();
        if parts.len() > 2 {
            shown = format!("{}/…/{}{mark}", parts[0], parts[parts.len() - 1]);
        }
    }
    if shown.chars().count() > LONG_URL {
        shown = shown.chars().take(LONG_URL - 1).collect::<String>() + "…";
    }
    Some(shown)
}
