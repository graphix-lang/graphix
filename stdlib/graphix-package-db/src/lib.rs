#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]

mod cursor;
mod encoding;
mod subscribe;
mod tree;
mod txn;
mod watch;

use cursor::{DbCursorNew, DbCursorRange, db_cursor_read, db_cursor_read_many};
use subscribe::{DbOnChange, DbOnInsert, DbOnRemove, DbSubscribe};
use tree::{
    DbTree, db_batch, db_checksum, db_compare_and_swap, db_contains_key, db_drop_tree,
    db_export, db_first, db_flush, db_generate_id, db_get, db_get_gt, db_get_lt,
    db_get_many, db_get_type, db_import, db_insert, db_is_empty, db_last, db_len,
    db_open, db_pop_max, db_pop_min, db_remove, db_size_on_disk, db_tree_names,
    db_was_recovered,
};
use txn::{
    DbTxnTree, db_txn_batch, db_txn_begin, db_txn_commit, db_txn_get, db_txn_insert,
    db_txn_remove, db_txn_rollback,
};

pub use tree::{DbValue, TreeValue};

graphix_derive::defpackage! {
    builtins => [
        db_get_type,
        db_open,
        db_flush,
        db_generate_id,
        db_tree_names,
        db_drop_tree,
        DbTree,
        db_get,
        db_insert,
        db_remove,
        db_contains_key,
        db_get_many,
        db_first,
        db_last,
        db_pop_min,
        db_pop_max,
        db_get_lt,
        db_get_gt,
        db_compare_and_swap,
        db_batch,
        db_len,
        db_is_empty,
        db_size_on_disk,
        db_was_recovered,
        db_checksum,
        db_export,
        db_import,
        DbCursorNew,
        db_cursor_read,
        db_cursor_read_many,
        DbCursorRange,
        DbSubscribe,
        DbOnChange,
        DbOnInsert,
        DbOnRemove,
        db_txn_begin,
        DbTxnTree,
        db_txn_get,
        db_txn_insert,
        db_txn_remove,
        db_txn_batch,
        db_txn_commit,
        db_txn_rollback,
    ],
}
