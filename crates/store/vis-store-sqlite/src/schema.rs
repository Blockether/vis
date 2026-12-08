const SCHEMA: &[u8] = include_bytes!("schema.gen.sql.zst");
const SCHEMA_LEN: usize =
    include_bytes!("../../../../contract/engine/resources/db/sqlite/schema.sql").len();

pub(crate) fn schema() -> crate::Result<String> {
    let bytes = vis_codec::compression::decompress(SCHEMA, SCHEMA_LEN)
        .map_err(|_| crate::Error::Invalid("The built-in store schema is not valid."))?;
    String::from_utf8(bytes)
        .map_err(|_| crate::Error::Invalid("The built-in store schema is not valid."))
}

const TURN_STATS: &[u8] = include_bytes!("turn_stats_28.gen.sql.zst");
const TURN_STATS_LEN: usize = include_bytes!("turn_stats_28.sql").len();

/// The SQL that upgrades generation 27 to generation 28 in one transaction.
pub(crate) fn turn_stats_upgrade() -> crate::Result<String> {
    let bytes = vis_codec::compression::decompress(TURN_STATS, TURN_STATS_LEN)
        .map_err(|_| crate::Error::Invalid("The built-in store upgrade is not valid."))?;
    String::from_utf8(bytes)
        .map_err(|_| crate::Error::Invalid("The built-in store upgrade is not valid."))
}

const ROOTS: &[u8] = include_bytes!("roots_30.gen.sql.zst");
const ROOTS_LEN: usize = include_bytes!("roots_30.sql").len();

/// The SQL that upgrades generation 29 to generation 30 in one transaction.
pub(crate) fn roots_upgrade() -> crate::Result<String> {
    let bytes = vis_codec::compression::decompress(ROOTS, ROOTS_LEN)
        .map_err(|_| crate::Error::Invalid("The built-in store upgrade is not valid."))?;
    String::from_utf8(bytes)
        .map_err(|_| crate::Error::Invalid("The built-in store upgrade is not valid."))
}

#[cfg(test)]
#[test]
fn embedded_schema_has_the_original_bytes() {
    for (name, load, expected) in [
        (
            "roots upgrade",
            roots_upgrade as fn() -> crate::Result<String>,
            include_str!("roots_30.sql"),
        ),
        (
            "turn stats upgrade",
            turn_stats_upgrade,
            include_str!("turn_stats_28.sql"),
        ),
        (
            "schema",
            schema,
            include_str!("../../../../contract/engine/resources/db/sqlite/schema.sql"),
        ),
    ] {
        assert_eq!(load().unwrap(), expected, "{name}");
    }
}
