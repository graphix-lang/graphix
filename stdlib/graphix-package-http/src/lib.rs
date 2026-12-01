#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use anyhow::Result;
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use futures::{StreamExt, TryStreamExt};
use graphix_compiler::{ExecCtx, Rt, effects::Effect, errf, rep};
use graphix_package_core::{
    CachedArgs, CachedArgsAsync, CachedVals, Calls, EvalCached, EvalCachedAsync, Held,
    Release, Reply,
};
use graphix_package_sys::{
    Chunks, Halves, StreamKind, chunks,
    serve::{Post, Running, Serve, Service, max_connections},
    stream_of,
};
use graphix_rt::GXRt;
use http_body_util::{BodyExt, Full, Limited, StreamBody, combinators::UnsyncBoxBody};
use hyper::{StatusCode, body::Frame};
use netidx_derive::{FromValue, IntoValue};
use netidx_value::{ValArray, Value};
use std::{
    fmt,
    io::{Error, ErrorKind},
    pin::Pin,
    sync::{Arc, LazyLock},
    task::{Context, Poll},
    time::Duration,
};
use tokio::{
    io::{AsyncRead, AsyncWrite, ReadBuf},
    sync::{oneshot, watch},
};

#[derive(Debug, Clone)]
struct ClientValue {
    // CR claude for claude: [structure/low] reqwest::Client is already a
    // reference-counted handle (cheap Clone, shared pool), so Arc<reqwest::Client>
    // here, in DEFAULT_CLIENT and in RequestArgs adds a second indirection and
    // allocation for nothing. Hold reqwest::Client directly and clone it. Found by
    // reading; not run. (http-sqlite-db1-07)
    inner: Arc<reqwest::Client>,
}

graphix_package_core::impl_abstract_arc!(
    ClientValue,
    static CLIENT_WRAPPER = "http::Client"
);

#[derive(Debug, Clone)]
struct ServerValue {
    inner: Arc<Running>,
}

graphix_package_core::impl_abstract_arc!(
    ServerValue,
    static SERVER_WRAPPER = "http::Server"
);

fn http_err(e: impl fmt::Display) -> Value {
    errf!("HTTPError", "{e}")
}

/// `e` with its whole source chain, which reqwest's and hyper's Display
/// leave out: a refused connection and an unknown host read alike
/// without it.
fn chain(e: impl std::error::Error + Send + Sync + 'static) -> impl fmt::Display {
    format_compact!("{:#}", anyhow::Error::from(e))
}

/// Headers from `[(name, value)]`; one that cannot be sent is an error.
fn value_to_header_map(
    v: &Value,
) -> std::result::Result<reqwest::header::HeaderMap, Value> {
    use reqwest::header::{HeaderName, HeaderValue};
    let mut map = reqwest::header::HeaderMap::new();
    let Value::Array(arr) = v else { return Ok(map) };
    for pair in arr.iter() {
        if let Some([Value::String(k), Value::String(v)]) = rep::tuple_elems(pair) {
            let name = HeaderName::from_bytes(k.as_bytes())
                .map_err(|e| http_err(format_args!("invalid header name {k:?}: {e}")))?;
            let val = HeaderValue::from_str(v).map_err(|e| {
                http_err(format_args!("invalid value for header {k}: {e}"))
            })?;
            map.append(name, val);
        }
    }
    Ok(map)
}

/// Headers as `[(name, value)]`, a value that is not UTF-8 decoded lossily.
fn headers_to_value<'a>(
    iter: impl Iterator<
        Item = (&'a hyper::header::HeaderName, &'a hyper::header::HeaderValue),
    >,
) -> Value {
    Value::Array(ValArray::from_iter(iter.map(|(k, v)| {
        let v = String::from_utf8_lossy(v.as_bytes());
        rep::tuple([
            Value::String(ArcStr::from(k.as_str())),
            Value::String(ArcStr::from(&*v)),
        ])
    })))
}

graphix_package_sys::stream_type!(pub(crate) BodyMark => "http::Body", BODY_WRAPPER, wrap_body);

/// How many bytes of a body that is a stream go out at once.
const CHUNK: usize = 64 << 10;

/// A body that arrives, read as a stream of the chunks it comes in.
fn incoming(
    arriving: impl futures::Stream<Item = std::io::Result<Bytes>> + Send + 'static,
) -> Value {
    wrap_body(StreamKind::reader(Chunks::new(Box::pin(arriving))))
}

/// `arriving` as a body of at most `max` bytes: a read past them fails,
/// and the first one where the response declares more.
fn capped(
    arriving: impl futures::Stream<Item = std::io::Result<Bytes>> + Send + 'static,
    max: u64,
    declared: Option<u64>,
) -> impl futures::Stream<Item = std::io::Result<Bytes>> + Send + 'static {
    let over = move || {
        Error::new(ErrorKind::InvalidData, format!("body over #max_body ({max} bytes)"))
    };
    let left = declared.is_none_or(|n| n <= max).then_some(max);
    futures::stream::try_unfold(
        (Box::pin(arriving), left),
        move |(mut arriving, left)| async move {
            let left = left.ok_or_else(over)?;
            match arriving.try_next().await? {
                None => Ok(None),
                Some(chunk) => match left.checked_sub(chunk.len() as u64) {
                    None => Err(over()),
                    Some(left) => Ok(Some((chunk, (arriving, Some(left))))),
                },
            }
        },
    )
}

/// A body that goes out: none, bytes sent whole under their length, or a
/// stream sent as it is read.
#[derive(Debug)]
enum Outgoing {
    Empty,
    Whole(Bytes),
    Stream(Arc<Halves>),
}

impl Outgoing {
    fn of(v: &Value) -> Option<Self> {
        Some(match v {
            Value::Null => Outgoing::Empty,
            Value::String(s) => Outgoing::Whole(Bytes::from_owner(s.clone())),
            Value::Bytes(b) => Outgoing::Whole((**b).clone()),
            v => Outgoing::Stream(stream_of(v)?),
        })
    }
}

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct Response {
    body: Value,
    headers: Value,
    status: u16,
    url: ArcStr,
}

fn parse_method(s: &str) -> std::result::Result<reqwest::Method, Value> {
    match s {
        "GET" => Ok(reqwest::Method::GET),
        "POST" => Ok(reqwest::Method::POST),
        "PUT" => Ok(reqwest::Method::PUT),
        "DELETE" => Ok(reqwest::Method::DELETE),
        "PATCH" => Ok(reqwest::Method::PATCH),
        "HEAD" => Ok(reqwest::Method::HEAD),
        "OPTIONS" => Ok(reqwest::Method::OPTIONS),
        other => Err(http_err(format_args!("unknown HTTP method: {other}"))),
    }
}

/// How long a client waits for a connection, unless it says otherwise.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(30);

static DEFAULT_CLIENT: LazyLock<Arc<reqwest::Client>> = LazyLock::new(|| {
    Arc::new(
        reqwest::Client::builder()
            .connect_timeout(CONNECT_TIMEOUT)
            .build()
            .expect("failed to create default HTTP client"),
    )
});

#[derive(Debug, Default)]
pub(crate) struct HttpClientEv;

impl<R: Rt> EvalCached<R> for HttpClientEv {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::http_client::NAME;

    fn eval(&mut self, _ctx: &mut ExecCtx<'_, R>, cached: &CachedVals) -> Option<Value> {
        use crate::sig::http_client::index as a;
        let timeout = cached.get::<Option<Duration>>(a::timeout)?;
        let default_headers = cached.value(a::default_headers)?;
        let redirect_limit = cached.get::<u32>(a::redirect_limit)?;
        let ca_cert = cached.get::<Option<Bytes>>(a::ca_cert)?;
        let connect_timeout = cached.get::<Option<Duration>>(a::connect_timeout)?;
        cached.value(a::trigger)?;
        let build = || {
            // CR claude for claude: [bug/low] #redirect_limit: u32:0 builds
            // Policy::limited(0), which answers every 3xx with a 'too many redirects'
            // error, so no setting lets a program see a redirect's status or Location.
            // Make 0 mean Policy::none() (the 3xx is the response) and say so in
            // mod.gxi's `client` doc, which does not describe #redirect_limit at all.
            // probe:
            // design/review-2026-11-16/repro/http-sqlite-db1-redirect-limit-zero.gx
            // (http-sqlite-db1-05)
            let mut builder = reqwest::Client::builder()
                .redirect(reqwest::redirect::Policy::limited(redirect_limit as usize));
            if let Some(timeout) = timeout {
                builder = builder.timeout(timeout);
            }
            if let Some(timeout) = connect_timeout {
                builder = builder.connect_timeout(timeout);
            }
            let headers = value_to_header_map(default_headers)?;
            if !headers.is_empty() {
                builder = builder.default_headers(headers);
            }
            if let Some(ca_cert) = &ca_cert {
                let certs = reqwest::Certificate::from_pem_bundle(ca_cert)
                    .map_err(|e| http_err(format_args!("invalid ca_cert PEM: {e}")))?;
                if certs.is_empty() {
                    return Err(http_err("invalid ca_cert PEM: no certificate in it"));
                }
                builder = builder.tls_certs_only(certs);
            }
            let client = builder.build().map_err(|e| {
                http_err(format_args!("failed to build client: {}", chain(e)))
            })?;
            Ok(CLIENT_WRAPPER.wrap(ClientValue { inner: Arc::new(client) }))
        };
        Some(build().unwrap_or_else(|e: Value| e))
    }
}

pub(crate) type HttpClient = CachedArgs<HttpClientEv>;

#[derive(Debug, Default)]
pub(crate) struct HttpDefaultClientEv;

impl<R: Rt> EvalCached<R> for HttpDefaultClientEv {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::http_default_client::NAME;

    fn eval(&mut self, _ctx: &mut ExecCtx<'_, R>, cached: &CachedVals) -> Option<Value> {
        cached.value(crate::sig::http_default_client::index::trigger)?;
        Some(CLIENT_WRAPPER.wrap(ClientValue { inner: DEFAULT_CLIENT.clone() }))
    }
}

pub(crate) type HttpDefaultClient = CachedArgs<HttpDefaultClientEv>;

#[derive(Debug, Default)]
pub(crate) struct HttpServerAddrEv;

impl<R: Rt> EvalCached<R> for HttpServerAddrEv {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::http_server_addr::NAME;

    fn eval(&mut self, _ctx: &mut ExecCtx<'_, R>, cached: &CachedVals) -> Option<Value> {
        let sv = cached
            .abstract_arg::<ServerValue>(crate::sig::http_server_addr::index::server)?;
        Some(Value::String(ArcStr::from(sv.inner.addr().to_string().as_str())))
    }
}

pub(crate) type HttpServerAddr = CachedArgs<HttpServerAddrEv>;

graphix_package_core::unit_image_state!(
    HttpClientEv,
    HttpDefaultClientEv,
    HttpServerAddrEv
);

#[derive(Debug)]
pub(crate) struct RequestArgs {
    method: ArcStr,
    headers: Value,
    body: Outgoing,
    timeout: Option<Duration>,
    max_body: Option<i64>,
    client: Arc<reqwest::Client>,
    url: ArcStr,
}

#[derive(Debug, Default)]
pub(crate) struct HttpRequestEv;

impl EvalCachedAsync for HttpRequestEv {
    type Args = RequestArgs;

    const NAME: &str = crate::sig::http_request::NAME;
    const CALLS: Calls = Calls::Concurrent;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::http_request::index as a;
        Some(RequestArgs {
            method: match rep::variant(cached.value(a::method)?)? {
                (method, []) => method.clone(),
                _ => return None,
            },
            headers: cached.value(a::headers)?.clone(),
            body: Outgoing::of(cached.value(a::body)?)?,
            timeout: cached.get::<Option<Duration>>(a::timeout)?,
            max_body: cached.get::<Option<i64>>(a::max_body)?,
            client: cached.abstract_arg::<ClientValue>(a::client)?.inner.clone(),
            url: cached.get::<ArcStr>(a::url)?,
        })
    }

    /// The answer is the response's head, as soon as it arrives, and its
    /// body as a stream of what follows.
    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let send = async {
                let max_body = match args.max_body {
                    None => None,
                    Some(n) => Some(u64::try_from(n).map_err(|_| {
                        http_err(format_args!("max_body must be at least 0, got {n}"))
                    })?),
                };
                let mut req =
                    args.client.request(parse_method(&args.method)?, &*args.url);
                let headers = value_to_header_map(&args.headers)?;
                if !headers.is_empty() {
                    req = req.headers(headers);
                }
                req = match args.body {
                    Outgoing::Empty => req,
                    Outgoing::Whole(body) => req.body(body),
                    Outgoing::Stream(body) => {
                        req.body(reqwest::Body::wrap_stream(chunks(body, CHUNK)))
                    }
                };
                if let Some(timeout) = args.timeout {
                    req = req.timeout(timeout);
                }
                let resp = req.send().await.map_err(|e| {
                    http_err(format_args!("request failed: {}", chain(e)))
                })?;
                let status = resp.status().as_u16();
                let url = ArcStr::from(resp.url().as_str());
                let headers = headers_to_value(resp.headers().iter());
                let declared = resp.content_length();
                let arriving = resp.bytes_stream().map_err(Error::other);
                let body = match max_body {
                    None => incoming(arriving),
                    Some(max) => incoming(capped(arriving, max, declared)),
                };
                Ok(Response { body, headers, status, url }.into())
            };
            send.await.unwrap_or_else(|e: Value| e)
        }
    }
}

graphix_package_core::unit_image_state!(HttpRequestEv);

pub(crate) type HttpRequest = CachedArgsAsync<HttpRequestEv>;

/// Where a request's answer goes. A reply whose body is a stream keeps
/// the handler's instance, which may be feeding it, until it is sent.
#[derive(Debug)]
struct Asker(oneshot::Sender<(Value, Option<Release>)>);

impl Reply for Asker {
    fn reply(self, v: Value) {
        let _ = self.0.send((v, None));
    }

    fn abandoned(&self) -> bool {
        self.0.is_closed()
    }

    fn reply_held(self, v: Value) -> Option<Held> {
        match ReplyFields::of(&v) {
            Ok(ReplyFields { body: Outgoing::Stream(_), .. }) => {
                let (held, release) = Held::new();
                let _ = self.0.send((v, Some(release)));
                Some(held)
            }
            Ok(_) | Err(_) => {
                self.reply(v);
                None
            }
        }
    }
}

/// Where a request's answer arrives. Dropped before it does (the client
/// went away), it wakes the server, which drops the request.
struct Awaiting {
    rx: oneshot::Receiver<(Value, Option<Release>)>,
    post: Post<Asker>,
}

impl Drop for Awaiting {
    fn drop(&mut self) {
        if !self.rx.is_terminated() {
            // closed before the wake, so the cycle it starts sees the asker gone
            self.rx.close();
            self.post.left()
        }
    }
}

/// What a response's body is to hyper.
type ResBody = UnsyncBoxBody<Bytes, Error>;

fn whole(body: Bytes) -> ResBody {
    Full::new(body).map_err(|never| match never {}).boxed_unsync()
}

fn text_response(status: StatusCode, msg: impl fmt::Display) -> hyper::Response<ResBody> {
    let mut response = hyper::Response::new(whole(Bytes::from(msg.to_string())));
    *response.status_mut() = status;
    response
}

/// A handler's reply, read from its value.
struct ReplyFields {
    body: Outgoing,
    headers: ValArray,
    status: u16,
}

impl ReplyFields {
    fn of(v: &Value) -> std::result::Result<Self, CompactString> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            body: Value,
            headers: ValArray,
            status: u16,
        }
        let Fields { body, headers, status } =
            v.clone().cast_to::<Fields>().map_err(|e| format_compact!("{e}"))?;
        match Outgoing::of(&body) {
            Some(body) => Ok(Self { body, headers, status }),
            None => Err(CompactString::const_new("its body is no text, bytes or stream")),
        }
    }
}

/// Dropped once a body that is a stream has been sent, or its connection
/// is gone: the handler's instance is released, and the server woken to
/// drop it.
struct Sent {
    release: Option<Release>,
    post: Post<Asker>,
}

impl Drop for Sent {
    fn drop(&mut self) {
        drop(self.release.take());
        self.post.left()
    }
}

fn build_hyper_response(
    v: &Value,
    release: Option<Release>,
    post: &Post<Asker>,
) -> hyper::Response<ResBody> {
    if let Value::Error(_) = v {
        log::error!(
            target: graphix_compiler::FAILURE_TARGET,
            "an http handler raised: {}",
            graphix_compiler::typ::Naked(v)
        );
        return text_response(StatusCode::INTERNAL_SERVER_ERROR, "Internal Server Error");
    }
    let ReplyFields { body, headers, status } = match ReplyFields::of(v) {
        Ok(f) => f,
        Err(e) => {
            let msg = format_args!("invalid response: {e}");
            return text_response(StatusCode::INTERNAL_SERVER_ERROR, msg);
        }
    };
    let mut response = hyper::Response::builder().status(status);
    // CR claude for claude: [bug/low] Framing belongs to the server. A Reply's
    // content-length is dropped here, but its transfer-encoding reaches hyper, which
    // then frames the response from it. A duplicated chunked header is sent as
    // `transfer-encoding: chunked, chunked` (chunked applied twice, which RFC 9112
    // forbids and intermediaries frame differently). gzip is sent as
    // `transfer-encoding: gzip, chunked` with `connection: close, chunked` over an
    // uncompressed body. A program copying an upstream response's headers into its
    // Reply does this unawares. Drop transfer-encoding beside content-length, and say
    // so in the Reply doc. probe:
    // design/review-2026-11-16/repro/x-security-http-reply-transfer-encoding.py
    // (x-security-03)
    for h in headers.iter() {
        if let Some([Value::String(k), Value::String(v)]) =
            rep::read_tuple(h).map(rep::Parts::elems)
            && !k.eq_ignore_ascii_case(hyper::header::CONTENT_LENGTH.as_str())
        {
            response = response.header(&**k, &**v);
        }
    }
    let body = match body {
        Outgoing::Empty => whole(Bytes::new()),
        Outgoing::Whole(body) => whole(body),
        Outgoing::Stream(body) => {
            let sent = Sent { release, post: post.clone() };
            let frames = chunks(body, CHUNK).map_ok(Frame::data).map(move |frame| {
                let _ = &sent;
                frame
            });
            StreamBody::new(frames).boxed_unsync()
        }
    };
    match response.body(body) {
        Ok(response) => response,
        Err(e) => {
            let msg = format_args!("invalid response: {e}");
            text_response(StatusCode::INTERNAL_SERVER_ERROR, msg)
        }
    }
}

/// Hand a request to the server's node as soon as its head is read, its
/// body a stream of at most `max_body` bytes, each part of it given
/// `body_timeout` to arrive. A body that declares itself over the limit
/// is 413, not dispatched.
async fn handle_http_request(
    req: hyper::Request<hyper::body::Incoming>,
    post: Post<Asker>,
    max_body: usize,
    body_timeout: Duration,
) -> hyper::Response<ResBody> {
    let (parts, body) = req.into_parts();
    let declared = parts
        .headers
        .get(hyper::header::CONTENT_LENGTH)
        .and_then(|v| v.to_str().ok()?.parse::<u64>().ok());
    if declared.is_some_and(|n| n > max_body as u64) {
        return text_response(StatusCode::PAYLOAD_TOO_LARGE, "Payload Too Large");
    }
    let arriving = futures::stream::unfold(
        Some(Limited::new(body, max_body)),
        move |body| async move {
            let mut body = body?;
            loop {
                let failed = |e: Error| Some((Err(e), None));
                return match tokio::time::timeout(body_timeout, body.frame()).await {
                    Err(_) => failed(Error::new(ErrorKind::TimedOut, "body timed out")),
                    Ok(None) => None,
                    Ok(Some(Err(e))) => failed(Error::other(e)),
                    Ok(Some(Ok(frame))) => match frame.into_data() {
                        Ok(data) => Some((Ok(data), Some(body))),
                        Err(_) => continue,
                    },
                };
            }
        },
    );
    #[derive(IntoValue)]
    #[value(shape = "graphix_compiler::rep::GraphixShape")]
    struct Fields {
        body: Value,
        headers: Value,
        method: ArcStr,
        path: ArcStr,
        query: Option<ArcStr>,
    }
    let request = Fields {
        body: incoming(arriving),
        headers: headers_to_value(parts.headers.iter()),
        method: ArcStr::from(parts.method.as_str()),
        path: ArcStr::from(parts.uri.path()),
        query: parts.uri.query().map(ArcStr::from),
    }
    .into();
    ask(post, request).await
}

/// Post a request to the server and wait for its answer.
async fn ask(mut post: Post<Asker>, request: Value) -> hyper::Response<ResBody> {
    let (reply_tx, rx) = oneshot::channel();
    if !post.ask(request, Asker(reply_tx)) {
        return text_response(StatusCode::SERVICE_UNAVAILABLE, "Service Unavailable");
    }
    let mut awaiting = Awaiting { rx, post };
    match (&mut awaiting.rx).await {
        Ok((reply, release)) => build_hyper_response(&reply, release, &awaiting.post),
        Err(_) => {
            text_response(StatusCode::INTERNAL_SERVER_ERROR, "Internal Server Error")
        }
    }
}

fn build_tls_acceptor(
    cert_pem: &[u8],
    key_pem: &[u8],
) -> std::result::Result<tokio_rustls::TlsAcceptor, Value> {
    let certs: Vec<_> = rustls_pemfile::certs(&mut &*cert_pem)
        .collect::<std::result::Result<_, _>>()
        .map_err(|e| http_err(format_args!("invalid cert PEM: {e}")))?;
    let key = rustls_pemfile::private_key(&mut &*key_pem)
        .map_err(|e| http_err(format_args!("invalid key PEM: {e}")))?
        .ok_or_else(|| http_err("no private key found in key PEM"))?;
    let config = rustls::ServerConfig::builder()
        .with_no_client_auth()
        .with_single_cert(certs, key)
        .map_err(|e| http_err(format_args!("TLS config error: {e}")))?;
    Ok(tokio_rustls::TlsAcceptor::from(Arc::new(config)))
}

enum MaybeTls {
    Plain(tokio::net::TcpStream),
    Tls(tokio_rustls::server::TlsStream<tokio::net::TcpStream>),
}

impl AsyncRead for MaybeTls {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<std::io::Result<()>> {
        match self.get_mut() {
            MaybeTls::Plain(s) => Pin::new(s).poll_read(cx, buf),
            MaybeTls::Tls(s) => Pin::new(s).poll_read(cx, buf),
        }
    }
}

impl AsyncWrite for MaybeTls {
    fn poll_write(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<std::io::Result<usize>> {
        match self.get_mut() {
            MaybeTls::Plain(s) => Pin::new(s).poll_write(cx, buf),
            MaybeTls::Tls(s) => Pin::new(s).poll_write(cx, buf),
        }
    }

    fn poll_flush(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<std::io::Result<()>> {
        match self.get_mut() {
            MaybeTls::Plain(s) => Pin::new(s).poll_flush(cx),
            MaybeTls::Tls(s) => Pin::new(s).poll_flush(cx),
        }
    }

    fn poll_shutdown(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<std::io::Result<()>> {
        match self.get_mut() {
            MaybeTls::Plain(s) => Pin::new(s).poll_shutdown(cx),
            MaybeTls::Tls(s) => Pin::new(s).poll_shutdown(cx),
        }
    }
}

/// One connection: its TLS handshake, if any, then its requests, until
/// `closing`, when it answers the requests it holds and closes.
async fn serve_connection(
    stream: tokio::net::TcpStream,
    tls: Option<tokio_rustls::TlsAcceptor>,
    post: Post<Asker>,
    limits: Limits,
    mut closing: watch::Receiver<bool>,
) {
    let io = match tls {
        None => MaybeTls::Plain(stream),
        Some(acceptor) => {
            match tokio::time::timeout(
                graphix_package_core::TLS_HANDSHAKE_TIMEOUT,
                acceptor.accept(stream),
            )
            .await
            {
                Ok(Ok(s)) => MaybeTls::Tls(s),
                Ok(Err(e)) => return log::error!("TLS handshake error: {e}"),
                Err(_) => return log::error!("TLS handshake timed out"),
            }
        }
    };
    let service = hyper::service::service_fn(|req| {
        let resp =
            handle_http_request(req, post.clone(), limits.max_body, limits.body_timeout);
        async move { Ok::<_, std::convert::Infallible>(resp.await) }
    });
    // CR claude for claude: [bug/medium] Nothing bounds writing a response.
    // header_timeout and body_timeout bound only what the server reads, so a client
    // that requests an answer bigger than the socket buffers (16 MiB in the probe) and
    // never reads it holds its connection and its max_connections permit until it
    // disconnects. 768 such clients lock every other client out. Bound the write: add a
    // `#send_timeout` to Limits and the gxi, enforced in
    // MaybeTls::poll_write/poll_flush by a deadline armed while a write is pending and
    // reset on progress. When it passes, fail the write with TimedOut, which closes the
    // connection and frees the permit. probe:
    // design/review-2026-11-16/repro/x-security-http-slow-read.py (x-security-02)
    let conn = hyper::server::conn::http1::Builder::new()
        .timer(hyper_util::rt::TokioTimer::new())
        .header_read_timeout(limits.header_timeout)
        .serve_connection(hyper_util::rt::TokioIo::new(io), service);
    let mut conn = std::pin::pin!(conn);
    let res = tokio::select! {
        res = conn.as_mut() => res,
        () = async { drop(closing.wait_for(|closing| *closing).await) } => {
            conn.as_mut().graceful_shutdown();
            conn.await
        }
    };
    if let Err(e) = res {
        log::error!("HTTP connection error: {}", chain(e));
    }
}

/// What a connection may take: a request's body, at most `max_body`
/// bytes in `body_timeout`, and its headers in `header_timeout`, counted
/// from when it may send them (a new connection, or the last response),
/// so a connection idle that long between requests is closed.
#[derive(Debug, Clone, Copy)]
struct Limits {
    max_body: usize,
    header_timeout: Duration,
    body_timeout: Duration,
}

/// What every connection of a server is served under.
#[derive(Clone)]
pub(crate) struct Settings {
    tls: Option<tokio_rustls::TlsAcceptor>,
    limits: Limits,
}

#[derive(Debug)]
pub(crate) struct Http;

impl Service for Http {
    type Asker = Asker;
    type Settings = Settings;

    const NAME: &str = crate::sig::http_serve::NAME;
    const TAG: &str = "HTTPError";
    const ARITY: usize = crate::sig::http_serve::ARITY;
    const ADDR: usize = crate::sig::http_serve::index::addr;
    const SETTINGS: std::ops::Range<usize> =
        crate::sig::http_serve::index::cert..crate::sig::http_serve::end::body_timeout;
    const HANDLER: usize = crate::sig::http_serve::index::handler;

    fn settings(args: &[Value]) -> std::result::Result<(usize, Settings), Value> {
        use crate::sig::http_serve::index as a;
        if args.len() != Self::SETTINGS.len() {
            return Err(http_err("expected six settings"));
        }
        let setting = |i: usize| &args[i - Self::SETTINGS.start];
        let (cert, key) = (setting(a::cert), setting(a::key));
        let tls = match (cert, key) {
            (Value::Bytes(cert), Value::Bytes(key)) => {
                Some(build_tls_acceptor(cert, key)?)
            }
            (Value::Null, Value::Null) => None,
            _ => return Err(http_err("both cert and key must be provided for TLS")),
        };
        let int = |v: &Value| match v {
            Value::I64(n) => Ok(*n),
            v => Err(http_err(format_args!("expected an integer, got {v}"))),
        };
        let duration = |v: &Value| match v {
            Value::Duration(d) => Ok(**d),
            v => Err(http_err(format_args!("expected a duration, got {v}"))),
        };
        let max_conns = max_connections(Self::TAG, setting(a::max_connections))?;
        let n = int(setting(a::max_body))?;
        let max_body = usize::try_from(n).map_err(|_| {
            http_err(format_args!("max_body must be at least 0, got {n}"))
        })?;
        let limits = Limits {
            max_body,
            header_timeout: duration(setting(a::header_timeout))?,
            body_timeout: duration(setting(a::body_timeout))?,
        };
        Ok((max_conns, Settings { tls, limits }))
    }

    fn connection(
        stream: tokio::net::TcpStream,
        settings: Settings,
        post: Post<Asker>,
        closing: watch::Receiver<bool>,
    ) -> impl Future<Output = ()> + Send {
        serve_connection(stream, settings.tls, post, settings.limits, closing)
    }

    fn value(server: Arc<Running>) -> Value {
        SERVER_WRAPPER.wrap(ServerValue { inner: server })
    }
}

pub(crate) type HttpServe<R> = Serve<R, Http>;

graphix_derive::defpackage! {
    registered => || {
        LazyLock::force(&BODY_WRAPPER);
    },
    builtins => [
        HttpClient,
        HttpDefaultClient,
        HttpServerAddr,
        HttpRequest,
        HttpServe as HttpServe<GXRt<X>>,
    ],
}

#[cfg(test)]
mod test {
    use super::*;
    use futures::{FutureExt, channel::mpsc};
    use graphix_compiler::BindId;
    use graphix_package_core::Inbox;

    /// A request and where its answer goes.
    type Asked = (Value, Asker);

    /// An asker that leaves after the server took its request wakes the
    /// server, its request's reply closed by then.
    #[test]
    fn an_asker_leaving_wakes_the_server() {
        let (tx, mut woken) = mpsc::channel(1);
        let inbox: Arc<Inbox<Asked>> = Arc::default();
        let id = BindId::new();
        let mut asking = Box::pin(ask(Post::new(tx, id, inbox.clone()), Value::Null));
        assert!(asking.as_mut().now_or_never().is_none());
        let posted = woken.try_recv().expect("the post's wake");
        assert_eq!(posted[0].0, id);
        let mut asked: Vec<Asked> = Vec::new();
        inbox.take(&mut asked);
        let [(_, reply)] = &asked[..] else { panic!("one request, not {}", asked.len()) };
        drop(asking);
        assert!(reply.abandoned());
        let left = woken.try_recv().expect("the leaving's wake");
        assert_eq!(left[0].0, id);
    }
}
