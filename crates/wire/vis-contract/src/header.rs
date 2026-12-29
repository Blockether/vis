//! The headers of a request or an answer, and the names of those that Vis knows.
//!
//! Code names a header with [`Header`], so a wrong name does not compile. A name that comes from
//! outside, such as one in the configuration, is a text.
use std::{borrow::Cow, fmt};

macro_rules! headers {
    ($($variant:ident => $name:literal,)*) => {
        /// A header that Vis reads or writes. The variants have the order of their names.
        #[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
        pub enum Header {
            $(#[doc = $name] $variant,)*
        }

        impl Header {
            /// The name in lower case.
            #[must_use]
            pub const fn name(self) -> &'static str {
                match self {
                    $(Self::$variant => $name,)*
                }
            }

            /// The header of a name in lower case.
            fn of(name: &str) -> Option<Self> {
                match name {
                    $($name => Some(Self::$variant),)*
                    _ => None,
                }
            }

            #[cfg(test)]
            const ALL: &[Self] = &[$(Self::$variant,)*];
        }
    };
}

headers! {
    Accept => "accept",
    AcceptEncoding => "accept-encoding",
    AcceptRanges => "accept-ranges",
    AllowCredentials => "access-control-allow-credentials",
    AllowHeaders => "access-control-allow-headers",
    AllowMethods => "access-control-allow-methods",
    AllowOrigin => "access-control-allow-origin",
    ExposeHeaders => "access-control-expose-headers",
    MaxAge => "access-control-max-age",
    RequestHeaders => "access-control-request-headers",
    AnthropicBeta => "anthropic-beta",
    BrowserAccess => "anthropic-dangerous-direct-browser-access",
    UnifiedReset => "anthropic-ratelimit-unified-reset",
    UnifiedStatus => "anthropic-ratelimit-unified-status",
    AnthropicVersion => "anthropic-version",
    ApnsCollapseId => "apns-collapse-id",
    ApnsPriority => "apns-priority",
    ApnsPushType => "apns-push-type",
    ApnsTopic => "apns-topic",
    Authorization => "authorization",
    CacheControl => "cache-control",
    CfAigAuthorization => "cf-aig-authorization",
    CfConnectingIp => "cf-connecting-ip",
    CfRay => "cf-ray",
    ChatgptAccountId => "chatgpt-account-id",
    Connection => "connection",
    ContentDisposition => "content-disposition",
    ContentEncoding => "content-encoding",
    ContentLength => "content-length",
    ContentRange => "content-range",
    ContentSecurityPolicy => "content-security-policy",
    ContentType => "content-type",
    Cookie => "cookie",
    CopilotIntegrationId => "copilot-integration-id",
    CopilotVisionRequest => "copilot-vision-request",
    Dpop => "dpop",
    DpopNonce => "dpop-nonce",
    EditorPluginVersion => "editor-plugin-version",
    EditorVersion => "editor-version",
    Etag => "etag",
    Expect => "expect",
    Host => "host",
    IdempotencyKey => "idempotency-key",
    IfModifiedSince => "if-modified-since",
    IfNoneMatch => "if-none-match",
    KeepAlive => "keep-alive",
    LastEventId => "last-event-id",
    LastModified => "last-modified",
    Location => "location",
    McpMethod => "mcp-method",
    McpName => "mcp-name",
    McpProtocolVersion => "mcp-protocol-version",
    McpSessionId => "mcp-session-id",
    OpenaiBeta => "openai-beta",
    OpenaiIntent => "openai-intent",
    Origin => "origin",
    Originator => "originator",
    ProxyAuthorization => "proxy-authorization",
    Range => "range",
    ReferrerPolicy => "referrer-policy",
    RequestId => "request-id",
    RetryAfter => "retry-after",
    RetryAfterMs => "retry-after-ms",
    WebSocketAccept => "sec-websocket-accept",
    WebSocketKey => "sec-websocket-key",
    WebSocketProtocol => "sec-websocket-protocol",
    WebSocketVersion => "sec-websocket-version",
    ServerTiming => "server-timing",
    SessionId => "session-id",
    Topic => "topic",
    TransferEncoding => "transfer-encoding",
    Ttl => "ttl",
    Upgrade => "upgrade",
    Urgency => "urgency",
    UserAgent => "user-agent",
    Vary => "vary",
    Via => "via",
    WebhookId => "webhook-id",
    WebhookSignature => "webhook-signature",
    WebhookTimestamp => "webhook-timestamp",
    WwwAuthenticate => "www-authenticate",
    AccelBuffering => "x-accel-buffering",
    AcsAction => "x-acs-action",
    AcsBodyHash => "x-acs-content-sha256",
    AcsDate => "x-acs-date",
    AcsToken => "x-acs-security-token",
    AcsNonce => "x-acs-signature-nonce",
    AcsVersion => "x-acs-version",
    BucketRegion => "x-amz-bucket-region",
    ApiKey => "x-api-key",
    App => "x-app",
    CodexTurnState => "x-codex-turn-state",
    ContentTypeOptions => "x-content-type-options",
    ForwardedFor => "x-forwarded-for",
    GithubApiVersion => "x-github-api-version",
    GithubDelivery => "x-github-delivery",
    GithubEvent => "x-github-event",
    GitlabEvent => "x-gitlab-event",
    GitlabEventUuid => "x-gitlab-event-uuid",
    GitlabToken => "x-gitlab-token",
    GoogApiKey => "x-goog-api-key",
    HubSignature => "x-hub-signature-256",
    Initiator => "x-initiator",
    LitellmCallId => "x-litellm-call-id",
    OpencodeSession => "x-opencode-session",
    XRequestId => "x-request-id",
    ClientName => "x-vis-client",
    ClientId => "x-vis-client-id",
    LeaseUnknown => "x-vis-client-lease-unknown",
    ClientPid => "x-vis-client-pid",
    ClientVersion => "x-vis-client-version",
    GatewaySecret => "x-vis-gateway-secret",
    TimeMs => "x-vis-gateway-time-ms",
    WorkMs => "x-vis-gateway-work-ms",
    MinGateway => "x-vis-min-gateway-protocol",
    Protocol => "x-vis-protocol",
    SuppressRecovery => "x-vis-suppress-registry-recovery",
    WebhookEvent => "x-webhook-event",
    GenericSignature => "x-webhook-signature-v2",
    GenericTimestamp => "x-webhook-timestamp",
    WebhookToken => "x-webhook-token",
}

impl Header {
    /// No name in the list is longer.
    const LONGEST: usize = 48;

    /// The header of a name in any letter case.
    #[must_use]
    pub fn named(name: &str) -> Option<Self> {
        let mut buffer = [0; Self::LONGEST];
        let lower = buffer.get_mut(..name.len())?;
        lower.copy_from_slice(name.as_bytes());
        lower.make_ascii_lowercase();
        Self::of(std::str::from_utf8(lower).ok()?)
    }

    /// Whether only the transport may write the header.
    #[must_use]
    pub const fn is_transport(self) -> bool {
        matches!(
            self,
            Self::Connection
                | Self::ContentLength
                | Self::Expect
                | Self::Host
                | Self::KeepAlive
                | Self::ProxyAuthorization
                | Self::TransferEncoding
                | Self::Upgrade
        )
    }

    /// Whether the value signs the request.
    #[must_use]
    pub const fn is_auth(self) -> bool {
        matches!(
            self,
            Self::ApiKey | Self::Authorization | Self::GoogApiKey | Self::ProxyAuthorization
        )
    }
}

/// The value of a header. One that Vis writes itself is static text.
pub type Text = Cow<'static, str>;

/// The name of a header in lower case.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Name {
    Known(Header),
    Other(Box<str>),
}

impl Name {
    fn new(name: &str) -> Self {
        Header::named(name).map_or_else(
            || Self::Other(name.to_ascii_lowercase().into()),
            Self::Known,
        )
    }

    #[must_use]
    pub fn text(&self) -> &str {
        match self {
            Self::Known(header) => header.name(),
            Self::Other(name) => name,
        }
    }
}

/// The headers of a request or an answer, sorted by name. A name is there once.
#[derive(Clone, Default, Eq, PartialEq)]
pub struct Headers(Vec<(Name, Text)>);

/// Values can be secret, so only the names show.
impl fmt::Debug for Headers {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_set()
            .entries(self.0.iter().map(|(name, _)| name.text()))
            .finish()
    }
}

impl Headers {
    /// An answer with the CORS and cache headers fits in one block.
    const USUAL: usize = 12;

    #[must_use]
    pub const fn new() -> Self {
        Self(Vec::new())
    }

    fn find(&self, header: Header) -> Result<usize, usize> {
        self.0.binary_search_by(|(name, _)| match name {
            Name::Known(known) => known.cmp(&header),
            Name::Other(name) => (**name).cmp(header.name()),
        })
    }

    fn find_named(&self, name: &str) -> Result<usize, usize> {
        self.0.binary_search_by(|(held, _)| {
            let name = name.bytes().map(|b| b.to_ascii_lowercase());
            held.text().bytes().cmp(name)
        })
    }

    fn at(&self, place: Result<usize, usize>) -> Option<&str> {
        let (_, value) = self.0.get(place.ok()?)?;
        Some(value)
    }

    fn put(&mut self, place: Result<usize, usize>, name: impl FnOnce() -> Name, value: Text) {
        match place {
            Ok(at) => {
                if let Some((_, held)) = self.0.get_mut(at) {
                    *held = value;
                }
            }
            Err(at) => {
                if self.0.capacity() == 0 {
                    self.0.reserve_exact(Self::USUAL);
                }
                self.0.insert(at, (name(), value));
            }
        }
    }

    #[must_use]
    pub fn get(&self, header: Header) -> Option<&str> {
        self.at(self.find(header))
    }

    /// The value of a header whose name comes from outside, in any letter case.
    #[must_use]
    pub fn get_named(&self, name: &str) -> Option<&str> {
        self.at(self.find_named(name))
    }

    #[must_use]
    pub fn has(&self, header: Header) -> bool {
        self.find(header).is_ok()
    }

    pub fn insert(&mut self, header: Header, value: impl Into<Text>) {
        self.put(self.find(header), || Name::Known(header), value.into());
    }

    /// Set a header whose name comes from outside.
    pub fn insert_named(&mut self, name: &str, value: impl Into<Text>) {
        self.put(self.find_named(name), || Name::new(name), value.into());
    }

    /// Add a value to a header that can come more than once.
    pub fn append_named(&mut self, name: &str, value: &str) {
        match self.find_named(name) {
            Ok(at) => {
                if let Some((_, held)) = self.0.get_mut(at) {
                    let held = held.to_mut();
                    held.push_str(", ");
                    held.push_str(value);
                }
            }
            absent => self.put(absent, || Name::new(name), value.to_owned().into()),
        }
    }

    pub fn remove(&mut self, header: Header) -> Option<Text> {
        let at = self.find(header).ok()?;
        Some(self.0.remove(at).1)
    }

    pub fn retain(&mut self, keep: impl Fn(&str) -> bool) {
        self.0.retain(|(name, _)| keep(name.text()));
    }

    /// The names in lower case and the values, sorted by name.
    pub fn iter(&self) -> impl ExactSizeIterator<Item = (&str, &str)> {
        self.0.iter().map(|(name, value)| (name.text(), &**value))
    }

    #[must_use]
    pub const fn len(&self) -> usize {
        self.0.len()
    }

    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Take over `more`. A header that both have gets the value of `more`.
    pub fn merge(&mut self, more: Self) {
        for (name, value) in more.0 {
            let place = match &name {
                Name::Known(header) => self.find(*header),
                Name::Other(name) => self.find_named(name),
            };
            self.put(place, || name, value);
        }
    }
}

impl IntoIterator for Headers {
    type Item = (Name, Text);
    type IntoIter = std::vec::IntoIter<Self::Item>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.into_iter()
    }
}

impl<const N: usize> From<[(Header, Text); N]> for Headers {
    fn from(rows: [(Header, Text); N]) -> Self {
        rows.into_iter().collect()
    }
}

impl<V: Into<Text>> FromIterator<(Header, V)> for Headers {
    fn from_iter<I: IntoIterator<Item = (Header, V)>>(rows: I) -> Self {
        let mut headers = Self::new();
        headers.extend(rows);
        headers
    }
}

impl<V: Into<Text>> Extend<(Header, V)> for Headers {
    fn extend<I: IntoIterator<Item = (Header, V)>>(&mut self, rows: I) {
        for (header, value) in rows {
            self.insert(header, value);
        }
    }
}

/// Headers whose names come from outside.
impl<'a, V: Into<Text>> FromIterator<(&'a str, V)> for Headers {
    fn from_iter<I: IntoIterator<Item = (&'a str, V)>>(rows: I) -> Self {
        let mut headers = Self::new();
        for (name, value) in rows {
            headers.insert_named(name, value);
        }
        headers
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_variants_have_the_order_of_their_names() {
        assert!(Header::ALL.is_sorted_by(|a, b| a < b && a.name() < b.name()));
        let upper = |h: &Header| h.name().to_ascii_uppercase();
        assert!(
            Header::ALL
                .iter()
                .all(|h| Header::named(&upper(h)) == Some(*h))
        );
        assert!(
            Header::ALL
                .iter()
                .all(|h| h.name() == h.name().to_ascii_lowercase())
        );
    }

    #[test]
    fn known_and_other_names_share_one_order() {
        let mut headers = Headers::new();
        for name in ["X-Test", "Vary", "content-type", "B-Side", "ACCEPT"] {
            headers.insert_named(name, "1");
        }
        headers.insert(Header::Vary, "2");
        headers.insert_named("x-TEST", "3");
        let names: Vec<_> = headers.iter().collect();
        assert_eq!(
            names,
            [
                ("accept", "1"),
                ("b-side", "1"),
                ("content-type", "1"),
                ("vary", "2"),
                ("x-test", "3")
            ]
        );
        assert_eq!(headers.get(Header::ContentType), Some("1"));
        assert_eq!(headers.get_named("X-Test"), Some("3"));
        assert_eq!(headers.get(Header::Origin), None);
        assert_eq!(headers.remove(Header::Vary).as_deref(), Some("2"));
        assert!(!headers.has(Header::Vary));
        headers.insert(Header::Vary, "new");
        let more = Headers::from([
            (Header::Accept, "json".into()),
            (Header::Origin, "o".into()),
        ]);
        headers.merge(more);
        assert_eq!(headers.get(Header::Accept), Some("json"));
        assert_eq!(headers.len(), 6);
        headers.append_named("Vary", "old");
        headers.append_named("B-side", "2");
        assert_eq!(headers.get(Header::Vary), Some("new, old"));
        assert_eq!(headers.get_named("b-side"), Some("1, 2"));
        assert_eq!(
            format!("{headers:?}"),
            r#"{"accept", "b-side", "content-type", "origin", "vary", "x-test"}"#
        );
    }
}
