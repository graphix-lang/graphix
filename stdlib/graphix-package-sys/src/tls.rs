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
    sync::{Arc, LazyLock, Weak},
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

pub fn crypto_provider() -> Arc<rustls::crypto::CryptoProvider> {
    static DEFAULT: LazyLock<Arc<rustls::crypto::CryptoProvider>> =
        LazyLock::new(|| Arc::new(rustls::crypto::aws_lc_rs::default_provider()));
    rustls::crypto::CryptoProvider::get_default()
        .cloned()
        .unwrap_or_else(|| Arc::clone(&DEFAULT))
}

/// A client config trusting `ca_cert`'s certificates, else the operating
/// system's certificate store.
fn client_config(ca_cert: &Option<Bytes>) -> Result<rustls::ClientConfig, Value> {
    use rustls_platform_verifier::ConfigVerifierExt;
    match ca_cert {
        Some(pem) => {
            let mut root_store = rustls::RootCertStore::empty();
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
            Ok(rustls::ClientConfig::builder_with_provider(crypto_provider())
                .with_safe_default_protocol_versions()
                .map_err(|e| errf!("TLSError", "TLS config error: {e}"))?
                .with_root_certificates(root_store)
                .with_no_client_auth())
        }
        None => rustls::ClientConfig::with_platform_verifier().map_err(|e| {
            errf!("TLSError", "platform certificate store unavailable: {e}")
        }),
    }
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
    rustls::ServerConfig::builder_with_provider(crypto_provider())
        .with_safe_default_protocol_versions()
        .map_err(|e| errf!("TLSError", "TLS config error: {e}"))?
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
#[path = "tls_test.rs"]
mod test;
