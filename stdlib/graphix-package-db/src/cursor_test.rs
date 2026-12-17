use super::*;
use crate::tree::{open_db, wrap_tree};

#[tokio::test]
async fn cursors_keep_the_database_registered() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().to_str().unwrap();
    let db = open_db(path.into()).await?;
    let weak = Arc::downgrade(&db);
    let value = wrap_tree(db.clone(), db.open_tree("t")?, Some(Typ::String));
    let Value::Abstract(value) = value else { panic!("expected tree") };
    let tree = value.downcast_ref::<TreeValue>().unwrap().inner.clone();
    let tree_weak = Arc::downgrade(&tree);
    let cursor = wrap_cursor(Ok(Some(tree.tree.iter())), tree);
    drop(value);
    assert!(tree_weak.upgrade().is_some(), "cursor must retain its tree");
    drop(db);
    let owner = weak.upgrade().expect("cursor must retain the registered database");
    assert!(Arc::ptr_eq(&owner, &open_db(path.into()).await?));
    drop(cursor);
    Ok(())
}
