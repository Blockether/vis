//! Read a single Safari password table from a user-selected export in memory.
use std::io::{Cursor, Read};
use zeroize::Zeroizing;
use zip::{
    CompressionMethod, ZipArchive,
    read::{ArchiveOffset, Config},
    unstable::read::ZipIterable,
};

const MIB: usize = 1024 * 1024;
const MAX_ENTRIES: usize = 128;
const MAX_FILE: usize = 16 * MIB;
const MAX_CSV_TOTAL: usize = 32 * MIB;
const MAX_TOTAL: usize = 256 * MIB;
const INVALID: &str = "Choose an intact, unencrypted Safari export ZIP.";
const LIMIT: &str = "Safari export too large. Export passwords only, up to 16 MB.";
const MISSING: &str = "No Safari passwords CSV found. Include passwords in the export.";
const MULTIPLE: &str = "Multiple password tables found. Choose one passwords CSV.";

fn safe_path(name: &str) -> bool {
    if name.len() > 1024 || name.contains(['\\', ':']) || name.chars().any(char::is_control) {
        return false;
    }
    let path = name.strip_suffix('/').unwrap_or(name);
    path.split('/')
        .enumerate()
        .all(|(depth, part)| depth < 8 && part.len() <= 255 && !matches!(part, "" | "." | ".."))
}

fn safari_header(line: &[u8]) -> bool {
    let Ok(line) = std::str::from_utf8(line) else {
        return false;
    };
    let line = line
        .strip_prefix('\u{feff}')
        .unwrap_or(line)
        .trim_end_matches(['\r', '\n']);
    // These fixed column names never contain commas. Accept CSV quotes, but
    // require the complete Safari header, including the older layout without Notes.
    let mut fields = line.split(',').map(|field| {
        field
            .strip_prefix('"')
            .and_then(|s| s.strip_suffix('"'))
            .unwrap_or(field)
    });
    fields.next() == Some("Title")
        && matches!(fields.next(), Some("URL" | "Url"))
        && fields.next() == Some("Username")
        && fields.next() == Some("Password")
        && matches!(
            (fields.next(), fields.next(), fields.next()),
            (Some("OTPAuth"), None, None) | (Some("Notes"), Some("OTPAuth"), None)
        )
}

fn table(reader: &mut impl Read, size: usize) -> Result<Option<Zeroizing<Vec<u8>>>, &'static str> {
    // Look only at the first line of unrelated tables, even if they contain cards.
    let mut prefix = Zeroizing::new([0; 128]);
    let mut len = 0;
    for byte in prefix.iter_mut().take(size) {
        reader
            .read_exact(std::slice::from_mut(byte))
            .map_err(|_| INVALID)?;
        len += 1;
        if matches!(*byte, b'\n' | b'\r') {
            break;
        }
    }
    if !safari_header(&prefix[..len]) {
        return Ok(None);
    }

    // One allocation avoids leaving copies behind on Vec growth. Check EOF to
    // force CRC verification and reject a stream larger than its declared size.
    let mut contents = Zeroizing::new(vec![0; size]);
    contents[..len].copy_from_slice(&prefix[..len]);
    reader
        .read_exact(&mut contents[len..])
        .map_err(|_| INVALID)?;
    if reader.read(&mut prefix[..1]).map_err(|_| INVALID)? != 0 {
        return Err(INVALID);
    }
    Ok(Some(contents))
}

pub(super) fn passwords(archive: &[u8]) -> Result<Zeroizing<Vec<u8>>, &'static str> {
    if archive.len() > MAX_FILE {
        return Err(LIMIT);
    }
    let config = Config {
        archive_offset: ArchiveOffset::Known(0),
    };
    // Check the count before allocating the full central directory index.
    let count = ZipIterable::try_new(Cursor::new(archive), config)
        .map_err(|_| INVALID)?
        .len();
    if count > MAX_ENTRIES {
        return Err(LIMIT);
    }
    let mut zip = ZipArchive::with_config(config, Cursor::new(archive)).map_err(|_| INVALID)?;
    if zip.len() != count {
        return Err(INVALID);
    }
    zip.validate_header_consistency().map_err(|_| INVALID)?;

    let mut remaining = MAX_TOTAL;
    let mut csv_remaining = MAX_CSV_TOTAL;
    let mut selected = None;
    for index in 0..count {
        let mut file = zip.by_index(index).map_err(|_| INVALID)?;
        let name = file.name().map_err(|_| INVALID)?;
        if file.encrypted()
            || file.is_symlink()
            || file.enclosed_name().is_none()
            || !safe_path(&name)
            || !matches!(
                file.unix_mode().unwrap_or(0) & 0o170000,
                0 | 0o040000 | 0o100000
            )
            || !matches!(
                file.compression(),
                CompressionMethod::Stored | CompressionMethod::Deflated
            )
        {
            return Err(INVALID);
        }
        let size = usize::try_from(file.size()).map_err(|_| LIMIT)?;
        remaining = remaining.checked_sub(size).ok_or(LIMIT)?;
        if file.is_dir()
            || !name
                .rsplit_once('.')
                .is_some_and(|(_, ext)| ext.eq_ignore_ascii_case("csv"))
        {
            continue;
        }
        if size > MAX_FILE {
            return Err(LIMIT);
        }
        csv_remaining = csv_remaining.checked_sub(size).ok_or(LIMIT)?;
        if let Some(data) = table(&mut file, size)? {
            if selected.is_some() {
                return Err(MULTIPLE);
            }
            selected = Some(data);
        }
    }
    selected.ok_or(MISSING)
}

#[cfg(test)]
mod tests {
    use super::passwords;
    use std::io::{Cursor, Write};
    use zip::{CompressionMethod, ZipWriter, write::SimpleFileOptions};

    const LOGINS: &[u8] = b"Title,URL,Username,Password,Notes,OTPAuth\r\nExample,https://example.test/,demo,sample,,\r\n";
    const CARDS: &[u8] = b"Title,Number,Expiration,Name\nExample,0000,00/00,example\n";

    fn archive(files: &[(&str, &[u8])], method: CompressionMethod) -> Vec<u8> {
        let mut zip = ZipWriter::new(Cursor::new(Vec::new()));
        let options = SimpleFileOptions::default().compression_method(method);
        for (name, data) in files {
            zip.start_file(name, options).unwrap();
            zip.write_all(data).unwrap();
        }
        zip.finish().unwrap().into_inner()
    }

    #[test]
    fn selects_only_the_password_table_by_header_in_a_localized_export() {
        let data = archive(
            &[
                ("Safari/Passwords.csv", CARDS),
                ("Safari/Historia.json", b"[]"),
                ("Safari/Hasła.CSV", LOGINS),
            ],
            CompressionMethod::Deflated,
        );
        assert_eq!(&**passwords(&data).unwrap(), LOGINS);
    }

    #[test]
    fn accepts_the_older_header_with_bom_and_quoted_columns() {
        let logins = b"\xef\xbb\xbf\"Title\",\"URL\",\"Username\",\"Password\",\"OTPAuth\"\nExample,https://example.test/,demo,sample,\n";
        let data = archive(&[("Senhas.csv", logins)], CompressionMethod::Stored);
        assert_eq!(&**passwords(&data).unwrap(), logins);
    }

    #[test]
    fn rejects_other_tables_duplicate_columns_and_multiple_password_files() {
        for other in [
            CARDS,
            b"Name,URL,Username,Password,Note\n",
            b"Title,URL,Username,Password,Password,OTPAuth\n",
            b"Title,URL,Username,Password,Notes,OTPAuth,Card\n",
        ] {
            assert!(
                passwords(&archive(
                    &[("Passwords.csv", other)],
                    CompressionMethod::Stored
                ))
                .is_err()
            );
        }
        let two = archive(
            &[("a.csv", LOGINS), ("b.csv", LOGINS)],
            CompressionMethod::Stored,
        );
        assert!(passwords(&two).is_err());
    }

    #[test]
    fn rejects_unsafe_paths_and_links_anywhere_without_repeating_names() {
        for path in [
            "../private.csv",
            "a/../private.csv",
            "/private.csv",
            "a\\private.csv",
            "C:/private.csv",
        ] {
            let data = archive(
                &[("logins.csv", LOGINS), (path, CARDS)],
                CompressionMethod::Stored,
            );
            let error = passwords(&data).unwrap_err();
            assert!(!error.contains("private"));
        }
        let mut zip = ZipWriter::new(Cursor::new(Vec::new()));
        let options = SimpleFileOptions::default();
        zip.start_file("logins.csv", options).unwrap();
        zip.write_all(LOGINS).unwrap();
        zip.add_symlink("alias.csv", "logins.csv", options).unwrap();
        assert!(passwords(&zip.finish().unwrap().into_inner()).is_err());
    }

    #[test]
    fn rejects_truncated_or_corrupt_data() {
        let mut data = archive(&[("login.csv", LOGINS)], CompressionMethod::Stored);
        assert!(passwords(&data[..data.len() - 3]).is_err());
        let index = data
            .windows(6)
            .position(|bytes| bytes == b"sample")
            .unwrap();
        data[index] ^= 1;
        assert!(passwords(&data).is_err());
    }

    #[test]
    fn bounds_the_number_of_entries_and_the_inflated_table() {
        let mut zip = ZipWriter::new(Cursor::new(Vec::new()));
        let options = SimpleFileOptions::default().compression_method(CompressionMethod::Deflated);
        zip.start_file("login.csv", options).unwrap();
        zip.write_all(LOGINS).unwrap();
        for index in 0..128 {
            zip.add_directory(format!("dir-{index}/"), options).unwrap();
        }
        assert!(passwords(&zip.finish().unwrap().into_inner()).is_err());

        let mut zip = ZipWriter::new(Cursor::new(Vec::new()));
        zip.start_file("login.csv", options).unwrap();
        zip.write_all(LOGINS).unwrap();
        for _ in 0..1024 {
            zip.write_all(&[0; 16 * 1024]).unwrap();
        }
        assert!(passwords(&zip.finish().unwrap().into_inner()).is_err());
    }
}
