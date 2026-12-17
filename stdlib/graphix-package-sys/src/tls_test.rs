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
        let cached =
            CachedVals::from_values([Some(ca), Some(host.clone()), Some(stream.clone())]);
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
