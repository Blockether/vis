const SCHEMA: &[u8] = include_bytes!("schema.gen.sql.zst");
const SCHEMA_LEN: usize =
    include_bytes!("../../../../contract/engine/resources/db/sqlite/schema.sql").len();

pub(crate) fn schema() -> crate::Result<String> {
    let bytes = vis_codec::compression::decompress(SCHEMA, SCHEMA_LEN)
        .map_err(|_| crate::Error::Invalid("The built-in store schema is not valid."))?;
    String::from_utf8(bytes)
        .map_err(|_| crate::Error::Invalid("The built-in store schema is not valid."))
}

#[cfg(test)]
#[test]
fn embedded_schema_has_the_original_bytes() {
    for (name, load, expected) in [(
        "schema",
        schema as fn() -> crate::Result<String>,
        include_str!("../../../../contract/engine/resources/db/sqlite/schema.sql"),
    )] {
        assert_eq!(load().unwrap(), expected, "{name}");
    }
}
