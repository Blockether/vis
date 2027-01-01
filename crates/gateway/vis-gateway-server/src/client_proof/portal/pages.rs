//! Browser links to the signed-in page. The address is only a hint: the page
//! checks the gateway identity, and the owner still approves each person.
use crate::client::launch::{advertised_url, loopback};
use hyper::http::Uri;

/// A page address without a path. Every other form is dropped.
fn origin(address: &str) -> Option<(String, Uri)> {
    let text = address.contains("://").then_some(address)?;
    let url = advertised_url(text, 0).ok()?;
    let uri: Uri = url.parse().ok()?;
    if uri.scheme_str() == Some("https") {
        let origin = crate::endpoint::HttpsOrigin::parse(text)?;
        return Some((origin.to_string(), uri));
    }
    matches!(uri.path(), "" | "/").then_some((url, uri))
}

/// Browser keys need HTTPS. Only this machine itself is exempt.
fn usable(uri: &Uri) -> bool {
    uri.scheme_str() == Some("https") || uri.host().is_some_and(loopback)
}

/// The secret stays after `#`, so no server receives it.
fn browser_link(address: &str, name: &str, link: &str) -> String {
    let link = link
        .replace(':', "%3A")
        .replace('/', "%2F")
        .replace('#', "%23");
    format!("{address}/#/identity?{name}={link}")
}

/// Each address once, in the given order. No link means that it needs HTTPS.
pub(crate) fn pages<'a>(
    addresses: impl IntoIterator<Item = &'a str>,
    link: &str,
) -> Vec<(String, Option<String>)> {
    named(addresses, "invite", link)
}

/// The same with another name for the secret part.
pub(crate) fn named<'a>(
    addresses: impl IntoIterator<Item = &'a str>,
    name: &str,
    link: &str,
) -> Vec<(String, Option<String>)> {
    let mut pages: Vec<(String, Option<String>)> = Vec::new();
    for (address, uri) in addresses.into_iter().filter_map(origin) {
        if pages.iter().all(|(seen, _)| *seen != address) {
            let link = usable(&uri).then(|| browser_link(&address, name, link));
            pages.push((address, link));
        }
    }
    pages
}

/// The addresses for an invitation, the advertised one first. The owner's open
/// page replaces the loopback address of the gateway, which may serve no page.
pub(crate) fn offered<'a>(known: &'a [String], page: Option<&'a str>) -> Vec<&'a str> {
    let local =
        |address: &str| origin(address).is_some_and(|(_, uri)| uri.host().is_some_and(loopback));
    let known = known
        .iter()
        .map(String::as_str)
        .filter(|address| page.is_none() || !local(address));
    known.clone().take(1).chain(page).chain(known).collect()
}

/// Where a browser can reach this gateway: the advertised address first. A
/// loopback bind has no other address.
pub(crate) fn reachable(options: &crate::Options, port: u16) -> std::io::Result<Vec<String>> {
    let advertised = match &options.advertise {
        Some(address) => Some(address.clone()),
        None => crate::client::launch::host_address(&options.home)?,
    };
    list(&options.host, advertised, port)
}

fn list(host: &str, advertised: Option<String>, port: u16) -> std::io::Result<Vec<String>> {
    let mut addresses = Vec::new();
    if let Some(address) = advertised {
        if address
            .trim_start()
            .split_once("://")
            .is_some_and(|(scheme, _)| scheme.eq_ignore_ascii_case("https"))
        {
            addresses.extend(
                crate::endpoint::HttpsOrigin::parse(&address).map(|origin| origin.to_string()),
            );
        } else {
            addresses.push(advertised_url(&address, port)?);
        }
    }
    if loopback(host) {
        addresses.push(crate::server::url(host, port));
    } else {
        addresses.extend(crate::server::reachable_addresses(host, port));
    }
    Ok(addresses)
}

#[cfg(test)]
mod tests {
    use super::*;

    // A live gateway must not start a nested runtime to read advertised addresses.
    #[tokio::test(flavor = "current_thread")]
    async fn live_development_links_use_the_bound_origin() {
        let origin = "http://127.0.0.1:17990".to_owned();
        assert_eq!(offered(std::slice::from_ref(&origin), None)[0], origin);
    }

    #[test]
    fn a_loopback_bind_lists_the_advertised_address_and_itself() {
        let found = list("127.0.0.1", Some("https://vis.example.com".into()), 7890).unwrap();
        assert_eq!(found, ["https://vis.example.com", "http://127.0.0.1:7890"]);
    }

    // User report: the invitation offered the bare gateway port beside the page.
    #[test]
    fn the_open_page_replaces_the_loopback_address_of_the_gateway() {
        let local = "http://127.0.0.1:17990".to_owned();
        let public = "https://vis.example.com".to_owned();
        let page = "http://127.0.0.1:5373";
        assert_eq!(offered(std::slice::from_ref(&local), Some(page)), [page]);
        let known = [public.clone(), local.clone()];
        assert_eq!(pages(offered(&known, Some(page)), "x").len(), 2);
        assert_eq!(offered(&known, Some(page))[..2], [public.as_str(), page]);
        assert_eq!(offered(std::slice::from_ref(&local), None)[0], local);
    }

    #[test]
    fn https_links_use_one_canonical_origin() {
        let links = pages(
            [
                "https://Office.Example:443/",
                "https://office.example",
                "https://[::1]:8443",
                "https://100.64.0.10",
                "https://user@office.example",
                "https://office.example:0",
                "https://office.example//",
                "https://office.example?x",
                "https://office.example#x",
                "https://127.1",
                "https://0x7f000001",
                "https://bad_label.example",
                "https://bad..example",
                "https://%65xample.com",
                "https://example.com:65536",
            ],
            "test",
        );
        assert_eq!(
            links
                .into_iter()
                .map(|(address, link)| {
                    assert_eq!(link.unwrap(), format!("{address}/#/identity?invite=test"));
                    address
                })
                .collect::<Vec<_>>(),
            [
                "https://office.example",
                "https://[::1]:8443",
                "https://100.64.0.10"
            ]
        );
    }

    #[test]
    fn owner_invitation_checks_https_before_trimming_slashes() {
        let advertised = |url: &str| list("127.0.0.1", Some(url.to_owned()), 7890);
        for url in ["https://office.example//", "https://example.test/vis/"] {
            let known = advertised(url).unwrap();
            let links = pages(known.iter().map(String::as_str), "test");
            assert_eq!(links.len(), 1);
            assert_eq!(links[0].0, "http://127.0.0.1:7890");
            assert!(links[0].1.is_some());
        }
        let known = advertised("https://Office.Example:443/").unwrap();
        assert_eq!(
            pages(known.iter().map(String::as_str), "test")[0].0,
            "https://office.example"
        );
    }

    #[test]
    fn only_https_and_this_machine_get_a_link() {
        let found = pages(
            [
                "https://vis.example.com",
                "http://127.0.0.1:5373",
                "http://100.64.0.10:7890",
                "http://127.0.0.1:5373/",
                "https://vis.example.com/sub",
                "vis.example.com",
                "javascript://x",
            ],
            "vis://invite/person/ab#cd",
        );
        let tail = "/#/identity?invite=vis%3A%2F%2Finvite%2Fperson%2Fab%23cd";
        assert_eq!(
            found,
            [
                (
                    "https://vis.example.com".to_owned(),
                    Some(format!("https://vis.example.com{tail}"))
                ),
                (
                    "http://127.0.0.1:5373".to_owned(),
                    Some(format!("http://127.0.0.1:5373{tail}"))
                ),
                ("http://100.64.0.10:7890".to_owned(), None),
            ]
        );
    }
}
