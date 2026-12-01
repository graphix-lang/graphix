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

use cursor::{DbCursorNew, DbCursorRange, DbCursorRead, DbCursorReadMany};
use subscribe::{DbOnChange, DbOnInsert, DbOnRemove, DbSubscribe};
use tree::{
    DbBatch, DbChecksum, DbCompareAndSwap, DbContainsKey, DbDropTree, DbExport, DbFirst,
    DbFlush, DbGenerateId, DbGet, DbGetGt, DbGetLt, DbGetMany, DbGetType, DbImport,
    DbInsert, DbIsEmpty, DbLast, DbLen, DbPopMax, DbPopMin, DbRemove, DbSizeOnDisk,
    DbTree, DbTreeNames, DbWasRecovered, db_open,
};
use txn::{
    DbTxnBatch, DbTxnBegin, DbTxnCommit, DbTxnGet, DbTxnInsert, DbTxnRemove,
    DbTxnRollback, DbTxnTree,
};

pub use tree::{DbValue, TreeValue};

graphix_derive::defpackage! {
    builtins => [
        DbGetType,
        db_open,
        DbFlush,
        DbGenerateId,
        DbTreeNames,
        DbDropTree,
        DbTree,
        DbGet,
        DbInsert,
        DbRemove,
        DbContainsKey,
        DbGetMany,
        DbFirst,
        DbLast,
        DbPopMin,
        DbPopMax,
        DbGetLt,
        DbGetGt,
        DbCompareAndSwap,
        DbBatch,
        DbLen,
        DbIsEmpty,
        DbSizeOnDisk,
        DbWasRecovered,
        DbChecksum,
        DbExport,
        DbImport,
        DbCursorNew,
        DbCursorRead,
        DbCursorReadMany,
        DbCursorRange,
        DbSubscribe,
        DbOnChange,
        DbOnInsert,
        DbOnRemove,
        DbTxnBegin,
        DbTxnTree,
        DbTxnGet,
        DbTxnInsert,
        DbTxnRemove,
        DbTxnBatch,
        DbTxnCommit,
        DbTxnRollback,
    ],
}
