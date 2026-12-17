use super::*;
use tokio::io::{AsyncReadExt, AsyncWriteExt};

#[tokio::test]
async fn one_position_reads_writes_and_seeks() {
    let mut m = Memory::growable(b"hello");
    let mut two = [0u8; 2];
    m.read_exact(&mut two).await.unwrap();
    assert_eq!(&two, b"he");
    m.write_all(b"LLO, world").await.unwrap();
    assert_eq!(m.seek(SeekFrom::Start(0)).unwrap(), 0);
    let mut all = Vec::new();
    m.read_to_end(&mut all).await.unwrap();
    assert_eq!(all, b"heLLO, world");
    assert_eq!(m.seek(SeekFrom::End(2)).unwrap(), 14);
    m.write_all(b"!").await.unwrap();
    assert_eq!(&m.take_all()[..], b"heLLO, world\0\0!");
    assert_eq!(m.seek(SeekFrom::Current(0)).unwrap(), 0);
    assert!(m.seek(SeekFrom::Current(-1)).is_err());
}

#[tokio::test]
async fn a_fixed_stream_reads_and_refuses_a_write() {
    let mut m = Memory::fixed(Bytes::from_static(b"abc"));
    assert!(m.write_all(b"x").await.is_err());
    m.seek(SeekFrom::Start(1)).unwrap();
    let mut all = Vec::new();
    m.read_to_end(&mut all).await.unwrap();
    assert_eq!(all, b"bc");
    m.seek(SeekFrom::Start(9)).unwrap();
    assert_eq!(m.read(&mut [0u8; 4]).await.unwrap(), 0);
}
