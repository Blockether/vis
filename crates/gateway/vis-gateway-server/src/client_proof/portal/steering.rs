//! Private POST adapter. The host supplies the origin, login and target.
//! No global routes are registered here.
use super::{Bearer, Invalid};
use crate::client_proof::{
    authority::Client,
    session::steering::{Admissions, Desk, executor::actions::Offer, mention::Mention},
};
use crate::store::project_admin::note_share::desk::Desk as Chat;
use hyper::{
    Method, Request, Response, StatusCode,
    header::{
        AUTHORIZATION, CACHE_CONTROL, CONTENT_TYPE, HOST, HeaderName, HeaderValue, ORIGIN,
        X_CONTENT_TYPE_OPTIONS,
    },
};
use vis_codec::id::SharedSpaceId;
use vis_contract::space_agent::SpaceAgentAccepted;
use vis_store_sqlite::spaces::chat::File;

pub(crate) const MAX_BODY_BYTES: usize = 64 * 1024;

pub(crate) struct Post<'a> {
    pub origin: &'a str,
    pub request: &'a Request<Vec<u8>>,
}
impl Post<'_> {
    fn one(&self, key: HeaderName) -> Result<&str, Invalid> {
        let mut values = self.request.headers().get_all(key).iter();
        let value = values.next().ok_or(Invalid)?;
        if values.next().is_some() {
            return Err(Invalid);
        }
        value.to_str().map_err(|_| Invalid)
    }
    #[cfg(test)]
    pub(crate) fn verify_view<R: Admissions>(&self, client: &Client<'_, R>) -> Result<(), Invalid> {
        self.verify(client).map(|_| ())
    }
    fn verify<'a, 'login, R: Admissions>(
        &'a self,
        client: &'a Client<'login, R>,
    ) -> Result<Verified<'a, 'login, R>, Invalid> {
        let host = self.origin.strip_prefix("https://").ok_or(Invalid)?;
        if host.is_empty()
            || host.contains(['/', '@', '?', '#'])
            || self.request.method() != Method::POST
            || self.request.uri().query().is_some()
            || self.request.uri().scheme().is_some()
            || self.request.uri().authority().is_some()
            || self.one(HOST)? != host
            || self.one(ORIGIN)? != self.origin
            || self.one(CONTENT_TYPE)? != "application/json"
            || self.request.body().len() > MAX_BODY_BYTES
        {
            return Err(Invalid);
        }
        let bearer = Bearer::parse(self.one(AUTHORIZATION)?).ok_or(Invalid)?;
        if bearer.client != *client.target.client.as_bytes() {
            return Err(Invalid);
        }
        let credential = client
            .authority
            .resume(client.target, client.parties, &bearer.ticket)?;
        if !client.credential.login().matches(&credential) {
            return Err(Invalid);
        }
        client
            .authority
            .interactive(&credential, client.target, client.parties, |_| ())?;
        Ok(Verified {
            request: self.request,
            client,
        })
    }
}

struct Verified<'a, 'login, R> {
    request: &'a Request<Vec<u8>>,
    client: &'a Client<'login, R>,
}
impl<R: Admissions> Verified<'_, '_, R> {
    fn send(
        &self,
        desk: &mut Desk<'_, R>,
        chat: &Chat,
        slot: &mut Option<Offer>,
    ) -> Result<(Mention, SpaceAgentAccepted), Invalid> {
        slot.as_ref()
            .ok_or(Invalid)?
            .matches_question(self.request.body())?;
        slot.take()
            .ok_or(Invalid)?
            .receive(desk, chat, self.client, self.request.body())
    }
    fn read<T>(
        &self,
        chat: &mut Chat,
        space: &SharedSpaceId,
        agent: &[u8; 32],
        handoff: impl FnOnce(File) -> T,
    ) -> Result<T, Invalid> {
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Selection {
            message: i64,
            index: usize,
        }
        let bytes = self.request.body();
        if bytes.len() > 256 || bytes.iter().find(|b| !b.is_ascii_whitespace()) != Some(&b'{') {
            return Err(Invalid);
        }
        let selection: Selection = serde_json::from_slice(bytes).map_err(|_| Invalid)?;
        if !(1..=9_007_199_254_740_991).contains(&selection.message) || selection.index >= 8 {
            return Err(Invalid);
        }
        chat.result_file(
            self.client,
            space,
            agent,
            selection.message,
            selection.index,
            handoff,
        )
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Path {
    Offer,
    Ask,
    Read,
}
impl Path {
    pub(crate) const fn as_str(self) -> &'static str {
        match self {
            Self::Offer => "/offer",
            Self::Ask => "/ask",
            Self::Read => "/read",
        }
    }

    fn parse(path: &str) -> Option<Self> {
        [Self::Offer, Self::Ask, Self::Read]
            .into_iter()
            .find(|route| route.as_str() == path)
    }
}

/// The host resolves these targets from its private binding, never from wire data.
/// Keep the offer slot local to that binding and login.
pub(crate) enum Scope<'a, 'desk, R> {
    Send {
        desk: &'a mut Desk<'desk, R>,
        chat: &'a mut Chat,
        space: &'a SharedSpaceId,
        message: Option<i64>,
        slot: &'a mut Option<Offer>,
    },
    Read {
        chat: &'a mut Chat,
        space: &'a SharedSpaceId,
        agent: &'a [u8; 32],
    },
}

pub(crate) struct Reply {
    pub response: Response<Vec<u8>>,
    /// A newly admitted job for the host to take over, never part of the HTTP body.
    pub mention: Option<Mention>,
}

/// Request-local adapter. An uninstalled adapter never examines the request or resolves scope.
pub(crate) struct Dispatcher<'a, 'login, R> {
    service: Option<(&'a str, &'a Client<'login, R>)>,
}
impl<R> Default for Dispatcher<'_, '_, R> {
    fn default() -> Self {
        Self { service: None }
    }
}
impl<'a, 'login, R: Admissions> Dispatcher<'a, 'login, R> {
    pub(crate) fn installed(origin: &'a str, client: &'a Client<'login, R>) -> Self {
        Self {
            service: Some((origin, client)),
        }
    }

    /// None means unavailable/unmatched. A matched request fails closed with an empty 403.
    /// The scope resolver is invoked only after the POST proves the installed login.
    pub(crate) fn dispatch<'scope, 'desk>(
        &self,
        request: &Request<Vec<u8>>,
        scope: impl FnOnce(Path) -> Option<Scope<'scope, 'desk, R>>,
    ) -> Option<Reply>
    where
        'desk: 'scope,
        R: 'desk,
    {
        let (origin, client) = self.service?;
        let path = Path::parse(request.uri().path())?;
        let post = Post { origin, request };
        Some(
            post.verify(client)
                .and_then(|verified| verified.run(path, scope(path).ok_or(Invalid)?))
                .unwrap_or_else(|_| Reply {
                    response: response(StatusCode::FORBIDDEN, None, Vec::new()),
                    mention: None,
                }),
        )
    }
}

impl<R: Admissions> Verified<'_, '_, R> {
    fn run(&self, path: Path, scope: Scope<'_, '_, R>) -> Result<Reply, Invalid> {
        match (path, scope) {
            (
                Path::Offer | Path::Ask,
                Scope::Send {
                    desk,
                    chat,
                    space,
                    message,
                    slot,
                },
            ) => {
                if path == Path::Offer {
                    let body = self.request.body();
                    #[derive(serde::Deserialize)]
                    #[serde(deny_unknown_fields)]
                    struct Empty {
                        #[serde(skip)]
                        _marker: (),
                    }
                    if slot.is_some()
                        || body.len() > 256
                        || body.iter().find(|b| !b.is_ascii_whitespace()) != Some(&b'{')
                    {
                        return Err(Invalid);
                    }
                    let _: Empty = serde_json::from_slice(body).map_err(|_| Invalid)?;
                    let offer = desk.offer(chat, self.client, space, message)?;
                    let response = json(&offer.view()?)?;
                    *slot = Some(offer);
                    return Ok(Reply {
                        response,
                        mention: None,
                    });
                }
                let target = slot.as_ref().ok_or(Invalid)?.target();
                if &target.space != space || target.message != message {
                    return Err(Invalid);
                }
                let (mention, accepted) = self.send(desk, chat, slot)?;
                Ok(Reply {
                    response: json(&accepted)?,
                    mention: Some(mention),
                })
            }
            (Path::Read, Scope::Read { chat, space, agent }) => {
                self.read(chat, space, agent, |file| {
                    let mime = HeaderValue::from_str(&file.media_type).map_err(|_| Invalid)?;
                    Ok(Reply {
                        response: response(StatusCode::OK, Some(mime), file.bytes),
                        mention: None,
                    })
                })?
            }
            _ => Err(Invalid),
        }
    }
}

fn json(value: &impl serde::Serialize) -> Result<Response<Vec<u8>>, Invalid> {
    let body = vis_codec::json::to_vec(value).map_err(|_| Invalid)?;
    Ok(response(
        StatusCode::OK,
        Some(HeaderValue::from_static("application/json")),
        body,
    ))
}

fn response(status: StatusCode, mime: Option<HeaderValue>, body: Vec<u8>) -> Response<Vec<u8>> {
    let mut reply = Response::new(body);
    *reply.status_mut() = status;
    let headers = reply.headers_mut();
    headers.insert(CACHE_CONTROL, HeaderValue::from_static("no-store"));
    headers.insert(X_CONTENT_TYPE_OPTIONS, HeaderValue::from_static("nosniff"));
    if let Some(mime) = mime {
        headers.insert(CONTENT_TYPE, mime);
    }
    reply
}
