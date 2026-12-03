use crate::{BufferedRead, Halves, StreamKind, WholeStream, get_stream, wrap_tls};
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_compiler::{
    ExecCtx, errf,
    image::{self, ImageBuf},
};
use graphix_package_core::{
    CachedArgsAsync, CachedVals, Calls, EvalCachedAsync, ImageState,
    TLS_HANDSHAKE_TIMEOUT,
};
use netidx_core::pack::PackError;
use netidx_value::Value;
use std::{
    ptr,
    sync::{Arc, Weak},
    time::Duration,
};
use tokio::{net::TcpStream, time::timeout};
use tokio_rustls::{TlsAcceptor, TlsConnector};

/// A successful take empties the old handle; the returned stream owns its bytes.
async fn take_tcp(stream: &WholeStream) -> Result<BufferedRead<TcpStream>, Value> {
    match stream.take_stopping_lines().await {
        Some(whole) => whole
            .into_tcp()
            .ok_or_else(|| errf!("TLSError", "stream is not a plain TCP stream")),
        None => Err(errf!("TLSError", "stream unavailable")),
    }
}

async fn handshake<T, F: Future<Output = Result<T, Value>>>(
    stream: WholeStream,
    limit: Duration,
    exchange: impl FnOnce(BufferedRead<TcpStream>) -> F,
) -> Result<T, Value> {
    match timeout(limit, async {
        let tcp = take_tcp(&stream).await?;
        drop(stream);
        exchange(tcp).await
    })
    .await
    {
        Ok(result) => result,
        Err(_) => Err(timed_out()),
    }
}

fn timed_out() -> Value {
    errf!(
        "TLSError",
        "TLS handshake timed out after {}s",
        TLS_HANDSHAKE_TIMEOUT.as_secs()
    )
}

/// The stream a site last started a handshake on: a site upgrades each
/// stream once, so a new certificate, key or CA applies to later streams
/// and a wake restarts nothing.
#[derive(Debug, Default)]
struct Started(Weak<Halves>);

impl Started {
    /// The stream argument at `stream`, when it is one this site has not
    /// started on, without recording it yet.
    fn peek_new(&self, cached: &CachedVals, stream: usize) -> Option<Arc<Halves>> {
        let sv = get_stream(cached, stream)?;
        if ptr::eq(self.0.as_ptr(), Arc::as_ptr(&sv)) {
            return None;
        }
        Some(sv)
    }

    fn record(&mut self, sv: &Arc<Halves>) {
        self.0 = Arc::downgrade(sv);
    }
}

/// A TLS config and the arguments it was built from, or the error they
/// gave: rebuilt only when they change, so a site's connections share its
/// session cache.
type Built<K, C> = Option<(K, Result<Arc<C>, Value>)>;

/// The config `key` builds, from `slot` when it was built from `key`.
fn built<K: PartialEq, C>(
    slot: &mut Built<K, C>,
    key: K,
    build: impl FnOnce(&K) -> Result<C, Value>,
) -> Result<Arc<C>, Value> {
    match slot {
        Some((k, c)) if *k == key => c.clone(),
        _ => {
            let c = build(&key).map(Arc::new);
            *slot = Some((key, c.clone()));
            c
        }
    }
}

/// A started handshake exists only once a cycle has run; a config is
/// built again.
macro_rules! started_image_state {
    ($($t:ident),*) => {$(
        impl ImageState for $t {
            fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
                if self.started.0.strong_count() > 0 {
                    return Err(PackError::Application(image::NOT_QUIESCENT));
                }
                Ok(())
            }

            fn image_decode(
                _ctx: &mut ExecCtx<'_>,
                _buf: &mut &[u8],
            ) -> Result<Self, PackError> {
                Ok(Self::default())
            }
        }
    )*};
}

started_image_state!(TlsConnectEv, TlsAcceptEv);

#[derive(Debug, Default)]
pub(crate) struct TlsConnectEv {
    started: Started,
    config: Built<Option<Bytes>, rustls::ClientConfig>,
}

/// A client config trusting `ca_cert`'s certificates, else the webpki
/// roots.
// CR claude for claude: [risk/low] Without #ca_cert a sys::tls client trusts the
// webpki-roots bundle compiled into the binary. http::client and default_client trust
// the platform store through reqwest's rustls-platform-verifier, which on macOS and
// Windows also checks revocation. So a server whose CA the OS trusts (an enterprise CA)
// is reachable over http and refused over sys::tls. A CA the OS has distrusted stays
// trusted by sys::tls until graphix is rebuilt. tls.gxi does not say which roots it
// uses. Decide one default for both; rustls-platform-verifier is already in the
// dependency tree, so sys::tls can use it the way reqwest does. Found by reading; not
// run. (x-security-04)
// 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q18.2a): unify `sys::tls` default CA
// roots on `rustls-platform-verifier` (matching `http`) and document in `tls.gxi`.
fn client_config(ca_cert: &Option<Bytes>) -> Result<rustls::ClientConfig, Value> {
    let mut root_store = rustls::RootCertStore::empty();
    match ca_cert {
        Some(pem) => {
            for cert in rustls_pemfile::certs(&mut &**pem) {
                let cert =
                    cert.map_err(|e| errf!("TLSError", "invalid ca_cert PEM: {e}"))?;
                root_store
                    .add(cert)
                    .map_err(|e| errf!("TLSError", "invalid CA cert: {e}"))?;
            }
            if root_store.is_empty() {
                return Err(errf!(
                    "TLSError",
                    "invalid ca_cert PEM: no certificate in it"
                ));
            }
        }
        None => root_store.extend(webpki_roots::TLS_SERVER_ROOTS.iter().cloned()),
    }
    Ok(rustls::ClientConfig::builder()
        .with_root_certificates(root_store)
        .with_no_client_auth())
}

impl EvalCachedAsync for TlsConnectEv {
    type Args = Result<
        (Arc<rustls::ClientConfig>, rustls::pki_types::ServerName<'static>, WholeStream),
        Value,
    >;

    const NAME: &str = crate::sig::sys_tls_connect::NAME;
    const CANCEL_SAFE: bool = false;
    const CALLS: Calls = Calls::Concurrent;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_tls_connect::index as a;
        let ca_cert = match cached.value(a::ca_cert)? {
            Value::Null => None,
            Value::Bytes(b) => Some((**b).clone()),
            _ => {
                return Some(Err(errf!("TLSError", "ca_cert must be bytes or null")));
            }
        };
        let hostname = cached.get::<ArcStr>(a::hostname)?;
        let sv = self.started.peek_new(cached, a::stream)?;
        let config = match built(&mut self.config, ca_cert, client_config) {
            Ok(c) => c,
            Err(e) => return Some(Err(e)),
        };
        let server_name =
            match rustls::pki_types::ServerName::try_from(hostname.as_str().to_owned()) {
                Ok(sn) => sn,
                Err(e) => return Some(Err(errf!("TLSError", "invalid hostname: {e}"))),
            };
        self.started.record(&sv);
        Some(Ok((config, server_name, WholeStream::from_halves(sv))))
    }

    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let (config, server_name, sv) = match args {
                Ok(args) => args,
                Err(error) => return error,
            };
            let connector = TlsConnector::from(config);
            match handshake(sv, TLS_HANDSHAKE_TIMEOUT, |tcp| async move {
                connector
                    .connect(server_name, tcp)
                    .await
                    .map_err(|e| errf!("TLSError", "TLS handshake failed: {e}"))
            })
            .await
            {
                Ok(tls_stream) => {
                    wrap_tls(StreamKind::tls(tokio_rustls::TlsStream::Client(tls_stream)))
                }
                Err(error) => error,
            }
        }
    }
}

pub(crate) type TlsConnect = CachedArgsAsync<TlsConnectEv>;

#[derive(Debug, Default)]
pub(crate) struct TlsAcceptEv {
    started: Started,
    config: Built<(Bytes, Bytes), rustls::ServerConfig>,
}

/// A server config presenting the certificate chain in `cert_pem` with
/// the key in `key_pem`.
fn server_config(
    (cert_pem, key_pem): &(Bytes, Bytes),
) -> Result<rustls::ServerConfig, Value> {
    let certs: Vec<_> = rustls_pemfile::certs(&mut &**cert_pem)
        .collect::<Result<_, _>>()
        .map_err(|e| errf!("TLSError", "invalid cert PEM: {e}"))?;
    let key = match rustls_pemfile::private_key(&mut &**key_pem) {
        Ok(Some(k)) => k,
        Ok(None) => return Err(errf!("TLSError", "no private key found in key PEM")),
        Err(e) => return Err(errf!("TLSError", "invalid key PEM: {e}")),
    };
    rustls::ServerConfig::builder()
        .with_no_client_auth()
        .with_single_cert(certs, key)
        .map_err(|e| errf!("TLSError", "TLS config error: {e}"))
}

impl EvalCachedAsync for TlsAcceptEv {
    type Args = Result<(Arc<rustls::ServerConfig>, WholeStream), Value>;

    const NAME: &str = crate::sig::sys_tls_accept::NAME;
    const CANCEL_SAFE: bool = false;
    const CALLS: Calls = Calls::Concurrent;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_tls_accept::index as a;
        let cert = cached.get::<Bytes>(a::cert)?;
        let key = cached.get::<Bytes>(a::key)?;
        let sv = self.started.peek_new(cached, a::stream)?;
        let config = match built(&mut self.config, (cert, key), server_config) {
            Ok(c) => c,
            Err(e) => return Some(Err(e)),
        };
        self.started.record(&sv);
        Some(Ok((config, WholeStream::from_halves(sv))))
    }

    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let (config, sv) = match args {
                Ok(args) => args,
                Err(error) => return error,
            };
            let acceptor = TlsAcceptor::from(config);
            match handshake(sv, TLS_HANDSHAKE_TIMEOUT, |tcp| async move {
                acceptor
                    .accept(tcp)
                    .await
                    .map_err(|e| errf!("TLSError", "TLS accept failed: {e}"))
            })
            .await
            {
                Ok(tls_stream) => {
                    wrap_tls(StreamKind::tls(tokio_rustls::TlsStream::Server(tls_stream)))
                }
                Err(error) => error,
            }
        }
    }
}

pub(crate) type TlsAccept = CachedArgsAsync<TlsAcceptEv>;

#[cfg(test)]
mod test {
    use super::*;
    use arcstr::literal;
    use netidx_value::ValArray;

    #[tokio::test]
    async fn invalid_ca_does_not_consume_stream() {
        for ca in [
            Value::Bool(false),
            Value::I64(1),
            Value::String(literal!("not a certificate")),
            Value::Array(ValArray::from([Value::I64(1)])),
        ] {
            let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
            let stream = crate::wrap_tcp(StreamKind::duplex(file));
            let halves = crate::stream_of(&stream).unwrap();
            let host = Value::String(literal!("localhost"));
            let cached = CachedVals::from_values([
                Some(ca),
                Some(host.clone()),
                Some(stream.clone()),
            ]);
            let mut connect = TlsConnectEv::default();
            let args = connect.prepare_args(&cached).unwrap();
            assert_eq!(
                TlsConnectEv::eval(args).await,
                errf!("TLSError", "ca_cert must be bytes or null")
            );
            assert!(halves.reader().await.is_some());
            let cached =
                CachedVals::from_values([Some(Value::Null), Some(host), Some(stream)]);
            assert!(connect.prepare_args(&cached).is_some());
        }
    }

    /// A site's connections share one config while its CA stands, and so
    /// its session cache.
    #[tokio::test]
    async fn connections_share_a_config() {
        let mut connect = TlsConnectEv::default();
        let mut config = || {
            let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
            let stream = crate::wrap_tcp(StreamKind::duplex(file));
            let host = Value::String(literal!("localhost"));
            let cached =
                CachedVals::from_values([Some(Value::Null), Some(host), Some(stream)]);
            connect.prepare_args(&cached).unwrap().unwrap().0
        };
        let (first, second) = (config(), config());
        assert!(Arc::ptr_eq(&first, &second));
    }

    #[tokio::test]
    async fn handshake_deadline_includes_stream_lock() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        let _reader = stream.reader().await;
        let result = timeout(
            Duration::from_millis(100),
            handshake(
                WholeStream::from_halves(stream.clone()),
                Duration::from_millis(5),
                |_| std::future::ready(Ok(())),
            ),
        )
        .await
        .expect("stream acquisition exceeded the handshake deadline");
        assert_eq!(result.unwrap_err(), timed_out());
    }

    #[tokio::test]
    async fn bad_ca_or_hostname_allows_retry_on_same_stream() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = crate::wrap_tcp(StreamKind::duplex(file));
        let host = Value::String(literal!("localhost"));
        let mut connect = TlsConnectEv::default();
        // Empty PEM bytes is reachable under [bytes, null] and must not consume the stream.
        let bad_ca = CachedVals::from_values([
            Some(Value::Bytes(Bytes::new().into())),
            Some(host.clone()),
            Some(stream.clone()),
        ]);
        let err = TlsConnectEv::eval(connect.prepare_args(&bad_ca).unwrap()).await;
        assert!(matches!(err, Value::Error(_)), "expected TLSError, got {err}");
        // Invalid hostname must also leave the stream retryable.
        let bad_host = CachedVals::from_values([
            Some(Value::Null),
            Some(Value::String(literal!(""))),
            Some(stream.clone()),
        ]);
        let err = TlsConnectEv::eval(connect.prepare_args(&bad_host).unwrap()).await;
        assert!(matches!(err, Value::Error(_)), "expected TLSError, got {err}");
        // Corrected arguments now succeed in prepare_args and record the stream.
        let good = CachedVals::from_values([
            Some(Value::Null),
            Some(host.clone()),
            Some(stream.clone()),
        ]);
        assert!(connect.prepare_args(&good).unwrap().is_ok());
        // Once started, the same stream is not started again.
        assert!(connect.prepare_args(&good).is_none());
    }

    #[tokio::test]
    async fn bad_server_cert_allows_retry_on_same_stream() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = crate::wrap_tcp(StreamKind::duplex(file));
        let mut accept = TlsAcceptEv::default();
        let bad = CachedVals::from_values([
            Some(Value::Bytes(Bytes::new().into())),
            Some(Value::Bytes(Bytes::new().into())),
            Some(stream.clone()),
        ]);
        let err = TlsAcceptEv::eval(accept.prepare_args(&bad).unwrap()).await;
        assert!(matches!(err, Value::Error(_)), "expected TLSError, got {err}");
        // Retrying on the same stream is still accepted by prepare_args.
        assert!(accept.prepare_args(&bad).is_some());
    }
}
