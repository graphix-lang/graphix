use super::*;
use crate::tree::open_db;
use poolshark::global::GPooled;
use std::thread::{self, ThreadId};

static ENCODED_ON: Mutex<Option<ThreadId>> = Mutex::new(None);

fn probe_key_arg(tree: &Arc<TxnTreeInner>, args: [Value; 1]) -> Result<GPooled<Vec<u8>>> {
    *ENCODED_ON.lock() = Some(thread::current().id());
    key_arg(tree, args)
}

#[tokio::test]
async fn txn_encoding_runs_on_a_blocking_thread() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let tree = TreeTxn {
        target: Target::Tree(db.open_tree("t")?),
        read: AHashMap::new(),
        write: AHashMap::new(),
    };
    let txn = Arc::new(TxnInner {
        state: Mutex::new(Some(TxnState {
            trees: vec![tree],
            opened: AHashMap::new(),
            pending_meta: AHashMap::new(),
            db,
        })),
    });
    let tree = TxnTreeValue {
        inner: Arc::new(TxnTreeInner { txn, tree_idx: 0, key_typ: Some(Typ::String) }),
    };
    let get =
        txn_op(tree, [Value::from("key")], probe_key_arg, |tree, key| tree.get(&key));
    assert!(ENCODED_ON.lock().is_none(), "a call not yet run must not encode");
    assert_eq!(get.await.unwrap(), None);
    assert_ne!(*ENCODED_ON.lock(), Some(thread::current().id()));
    assert!(ENCODED_ON.lock().is_some());
    Ok(())
}

/// A commit sends its changes to the trees' watches; one that fails
/// sends nothing.
#[tokio::test]
async fn commit_reaches_watches() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let tree = db.open_tree("t")?;
    let (tx, mut heard) = futures::channel::mpsc::unbounded();
    let _watch = db.watches(&tree).add(b"k", tx);
    let types = TreeTypes::string_to_string();
    let enc =
        |v: &str| crate::encoding::encode_value(&Value::String(ArcStr::from(v))).unwrap();
    let commit = |write: &str, read: bool| -> Result<result::Result<(), CommitError>> {
        let write = IVec::from(enc(write).as_slice());
        let mut state = TxnState {
            trees: Vec::new(),
            opened: AHashMap::new(),
            pending_meta: AHashMap::new(),
            db: db.clone(),
        };
        let t = state.open_tree(Some("t".into()), types.clone())?;
        if read {
            state.tree(t)?.get(b"k1")?;
            tree.insert(b"k1", enc("moved").as_slice())?;
        }
        state.tree(t)?.put(b"k1", Some(write.clone()))?;
        state.tree(t)?.put(b"other", Some(write))?;
        state.commit()
    };
    assert_eq!(commit("v", false)?, Ok(()));
    let batch = heard.try_recv()?;
    assert_eq!(batch.len(), 1);
    let change = &batch[0];
    assert_eq!(&*change.key, b"k1");
    assert_eq!(change.value.as_deref(), Some(enc("v").as_slice()));
    assert!(heard.try_recv().is_err(), "a key outside the prefix was heard");
    assert_eq!(commit("w", true)?, Err(CommitError::Conflict));
    assert!(heard.try_recv().is_err(), "a failed commit was heard");
    Ok(())
}

/// A commit that fails drops the tree it created, and a later open
/// starts it empty with its own types.
#[tokio::test]
async fn failed_commit_drops_its_new_tree() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let types = TreeTypes::string_to_string();
    let old = db.open_tree("old")?;
    let mut state = TxnState {
        trees: Vec::new(),
        opened: AHashMap::new(),
        pending_meta: AHashMap::new(),
        db: db.clone(),
    };
    let o = state.open_tree(Some("old".into()), types.clone())?;
    let f = state.open_tree(Some("fresh".into()), types)?;
    assert!(!db.tree_names().iter().any(|n| &**n == b"fresh"));
    state.tree(o)?.get(b"k")?;
    state.tree(f)?.put(b"k", Some(IVec::from(b"v")))?;
    old.insert(b"k", b"changed")?;
    let conflict = state.commit()?;
    assert_eq!(conflict, Err(CommitError::Conflict));
    assert!(!db.tree_names().iter().any(|n| &**n == b"fresh"));
    Ok(())
}
