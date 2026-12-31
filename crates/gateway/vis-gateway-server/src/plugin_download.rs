//! Read a bounded HTTPS response without following redirects.

use crate::argument;
use std::{future::poll_fn, io, time::Duration};
use vis_llm_providers::ports::{Header, HttpPort, HttpRequest, Method};

pub(crate) struct Download {
    pub accept: &'static str,
    pub limit: usize,
    pub unavailable: &'static str,
    pub not_found: &'static str,
    pub too_large: &'static str,
}

impl Download {
    pub(crate) async fn read(self, http: &dyn HttpPort, url: String) -> io::Result<Vec<u8>> {
        tokio::time::timeout(Duration::from_secs(20), self.read_once(http, url))
            .await
            .map_err(|_| argument(self.unavailable))?
    }

    async fn read_once(&self, http: &dyn HttpPort, url: String) -> io::Result<Vec<u8>> {
        let mut reply = http
            .send(HttpRequest {
                method: Method::Get,
                url,
                headers: [(Header::Accept, self.accept.into())].into(),
                body: vec![],
            })
            .await
            .map_err(|_| argument(self.unavailable))?;
        match reply.status {
            200 => (),
            300..=399 => return Err(argument("Plugin downloads cannot follow redirects.")),
            404 => return Err(argument(self.not_found)),
            _ => return Err(argument(self.unavailable)),
        }
        let mut bytes = vec![];
        while let Some(chunk) = poll_fn(|cx| reply.chunks.as_mut().poll_chunk(cx)).await {
            let chunk = chunk.map_err(|_| argument(self.unavailable))?;
            if bytes.len().saturating_add(chunk.len()) > self.limit {
                return Err(argument(self.too_large));
            }
            bytes.extend(chunk);
        }
        Ok(bytes)
    }
}
