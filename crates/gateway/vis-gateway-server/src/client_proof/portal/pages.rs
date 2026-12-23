//! Browser links to the signed-in page. The address is only a hint: the page
//! checks the gateway identity, and the owner still approves each person.
use crate::client::launch::{advertised_url, loopback};
use hyper::http::Uri;

/// A page address without a path. Every other form is dropped.
fn origin(address: &str) -> Option<(String, Uri)> {
    let text = address.contains("://").then_some(address)?;
    let url = advertised_url(text, 0).ok()?;
    let uri: Uri = url.parse().ok()?;
    matches!(uri.path(), "" | "/").then_some((url, uri))
}

/// Browser keys need HTTPS. Only this machine itself is exempt.
fn usable(uri: &Uri) -> bool {
    uri.scheme_str() == Some("https") || uri.host().is_some_and(loopback)
}

/// The secret stays after `#`, so no server receives it.
fn browser_link(address: &str, link: &str) -> String {
    let link = link
        .replace(':', "%3A")
        .replace('/', "%2F")
        .replace('#', "%23");
    format!("{address}/#/identity?invite={link}")
}

/// Each address once, in the given order. No link means that it needs HTTPS.
pub(crate) fn pages<'a>(
    addresses: impl IntoIterator<Item = &'a str>,
    link: &str,
) -> Vec<(String, Option<String>)> {
    let mut pages: Vec<(String, Option<String>)> = Vec::new();
    for (address, uri) in addresses.into_iter().filter_map(origin) {
        if pages.iter().all(|(seen, _)| *seen != address) {
            let link = usable(&uri).then(|| browser_link(&address, link));
            pages.push((address, link));
        }
    }
    pages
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

/// The same inside the running server.
pub(crate) async fn reachable_live(
    options: &crate::Options,
    port: u16,
) -> std::io::Result<Vec<String>> {
    let advertised = match &options.advertise {
        Some(address) => Some(address.clone()),
        None => configured(options.home.clone()).await?,
    };
    list(&options.host, advertised, port)
}

/// The config reader blocks on its own runtime, which a server thread refuses.
async fn configured(home: std::path::PathBuf) -> std::io::Result<Option<String>> {
    tokio::task::spawn_blocking(move || crate::client::launch::host_address(&home))
        .await
        .map_err(std::io::Error::other)?
}

fn list(host: &str, advertised: Option<String>, port: u16) -> std::io::Result<Vec<String>> {
    let mut addresses = Vec::new();
    if let Some(address) = advertised {
        addresses.push(advertised_url(&address, port)?);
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

    // The first live start of a gateway with a portal panicked here.
    #[tokio::test(flavor = "current_thread")]
    async fn the_configured_address_is_read_inside_a_running_server() {
        let home = std::env::temp_dir().join("vis-no-such-home-for-pages");
        assert_eq!(configured(home).await.unwrap(), None);
    }

    #[test]
    fn a_loopback_bind_lists_the_advertised_address_and_itself() {
        let found = list("127.0.0.1", Some("https://vis.example.com".into()), 7890).unwrap();
        assert_eq!(found, ["https://vis.example.com", "http://127.0.0.1:7890"]);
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
