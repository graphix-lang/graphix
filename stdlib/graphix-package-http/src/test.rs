use super::*;
use futures::{FutureExt, channel::mpsc};
use graphix_compiler::BindId;
use graphix_package_core::{Inbox, run, testing::prints};
use tokio::io::{AsyncReadExt, AsyncWriteExt};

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

run!(
    client_identity_and_default_client_sharing,
    r#"{
        let d1 = http::default_client(null)$;
        let d2 = http::default_client(null)$;
        let c1 = http::client(null)$;
        let c2 = http::client(null)$;
        (d1 == d2, c1 == c1, c1 != c2)
    }"#,
    prints("[true, true, true]")
);

run!(
    redirect_limit_zero_returns_3xx_response,
    r#"{
        let srv = http::serve(
            #addr: "127.0.0.1:0",
            #send_timeout: duration:5.s,
            #handler: |req| req ~ {
                body: "moved",
                headers: [("location", "/dest")],
                status: u16:302
            }
        )$;
        let addr = http::server_addr(srv);
        let c = http::client(#redirect_limit: u32:0, addr)$;
        let resp = http::get(c, "http://[addr]/start")$;
        let loc = array::find_map(resp.headers, |(k, v)| select k {
            "location" => v,
            _ => null
        });
        (resp.status, loc)
    }"#,
    prints(r#"[u16:302, "/dest"]"#)
);

#[tokio::test]
async fn reply_drops_transfer_encoding_and_content_length() {
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    let (tx, mut woken) = mpsc::channel(4);
    let inbox: Arc<Inbox<Asked>> = Arc::default();
    let post = Post::new(tx, BindId::new(), inbox.clone());
    let (_close_tx, close_rx) = watch::channel(false);
    let limits = Limits {
        max_body: 1024,
        header_timeout: Duration::from_secs(5),
        body_timeout: Duration::from_secs(5),
        send_timeout: Duration::from_secs(5),
    };
    let server = tokio::spawn(async move {
        let (stream, _) = listener.accept().await.unwrap();
        serve_connection(stream, None, post, limits, close_rx).await;
    });
    let reply_task = tokio::spawn(async move {
        let _ = woken.next().await;
        let mut asked = Vec::new();
        inbox.take(&mut asked);
        let (_, asker) = asked.pop().unwrap();
        let headers = ValArray::from_iter([
            Value::from((ArcStr::from("transfer-encoding"), ArcStr::from("chunked"))),
            Value::from((ArcStr::from("transfer-encoding"), ArcStr::from("gzip"))),
            Value::from((ArcStr::from("content-length"), ArcStr::from("999"))),
            Value::from((ArcStr::from("x-keep"), ArcStr::from("yes"))),
        ]);
        let reply = Value::from([
            (ArcStr::from("body"), Value::String(ArcStr::from("hello"))),
            (ArcStr::from("headers"), Value::Array(headers)),
            (ArcStr::from("status"), Value::U16(200)),
        ]);
        asker.reply(reply);
    });
    let mut client = tokio::net::TcpStream::connect(addr).await.unwrap();
    client
        .write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n")
        .await
        .unwrap();
    let mut raw = Vec::new();
    client.read_to_end(&mut raw).await.unwrap();
    reply_task.await.unwrap();
    server.await.unwrap();
    let text = String::from_utf8(raw).unwrap();
    let lower = text.to_ascii_lowercase();
    assert!(!lower.contains("transfer-encoding"), "unexpected TE header:\n{text}");
    assert!(lower.contains("content-length: 5\r\n"), "wrong CL header:\n{text}");
    assert!(lower.contains("x-keep: yes\r\n"), "missing x-keep header:\n{text}");
    assert!(text.ends_with("\r\n\r\nhello"), "wrong body:\n{text}");
}

#[tokio::test]
async fn send_timeout_closes_stalled_response() {
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    let (tx, mut woken) = mpsc::channel(4);
    let inbox: Arc<Inbox<Asked>> = Arc::default();
    let post = Post::new(tx, BindId::new(), inbox.clone());
    let (_close_tx, close_rx) = watch::channel(false);
    let limits = Limits {
        max_body: 1024,
        header_timeout: Duration::from_secs(10),
        body_timeout: Duration::from_secs(10),
        send_timeout: Duration::from_millis(150),
    };
    let server = tokio::spawn(async move {
        let (stream, _) = listener.accept().await.unwrap();
        serve_connection(stream, None, post, limits, close_rx).await;
    });
    let reply_task = tokio::spawn(async move {
        let _ = woken.next().await;
        let mut asked = Vec::new();
        inbox.take(&mut asked);
        let (_, asker) = asked.pop().unwrap();
        let big = Bytes::from(vec![b'x'; 16 * 1024 * 1024]);
        let reply = Value::from([
            (ArcStr::from("body"), Value::Bytes(big.into())),
            (ArcStr::from("headers"), Value::Array(ValArray::default())),
            (ArcStr::from("status"), Value::U16(200)),
        ]);
        asker.reply(reply);
    });
    let mut client = tokio::net::TcpStream::connect(addr).await.unwrap();
    client.write_all(b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n").await.unwrap();
    // Hold client open without reading: server must time out the stalled write.
    tokio::time::timeout(Duration::from_secs(5), server)
        .await
        .expect("stalled response write did not time out")
        .unwrap();
    reply_task.await.unwrap();
    drop(client);
}
