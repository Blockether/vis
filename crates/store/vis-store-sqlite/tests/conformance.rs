use vis_store::conformance::CASES;
use vis_store_sqlite::SqliteStore;

#[test]
fn sqlite_passes_each_store_conformance_case() {
    for (name, case) in CASES {
        let mut store = SqliteStore::memory().unwrap();
        case(&mut store).unwrap_or_else(|error| panic!("{name}: {error}"));
    }
}
