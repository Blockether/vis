use super::*;
use vis_core::ports::Random as _;

struct Dir(PathBuf);
impl Dir {
    fn new() -> Self {
        let dir = std::env::temp_dir().join(format!(
            "vis-media-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        std::fs::create_dir_all(dir.join("My Shots")).unwrap();
        Self(dir)
    }
    fn write(&self, name: &str, bytes: &[u8]) -> PathBuf {
        let path = self.0.join(name);
        std::fs::write(&path, bytes).unwrap();
        path
    }
}
impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

const PNG_HEAD: &[u8] = b"\x89PNG\r\n\x1a\n\x00\x00\x00\x0dIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x06\x00\x00\x00\x1f\x15\xc4\x89\x00\x00\x00\x0aIDAT";

#[test]
fn request_paths_become_sniffed_chips_as_in_vis() {
    let dir = Dir::new();
    let shot = dir.write("My Shots/shot one.png", PNG_HEAD);
    dir.write("clip.mov", b"\x00\x00\x00\x14ftypqt  \x00\x00\x00\x00qt  ");
    dir.write("fake.jpg", b"not an image");
    let root = dir.0.to_str().unwrap();
    let request = format!(
        "see '{}' and (clip.mov), fake.jpg, missing.png and {}",
        shot.display(),
        shot.display().to_string().replace(' ', "\\ ")
    );
    let previews = path_previews(&request, Some(root));
    let absolute = |p: &Path| std::path::absolute(p).unwrap().display().to_string();
    assert_eq!(
        previews,
        vec![
            json!({"filename":"shot one.png","media_type":"image/png","size":PNG_HEAD.len(),
                "size_label":format!("{}B", PNG_HEAD.len()),"path":absolute(&shot)}),
            json!({"filename":"clip.mov","media_type":"video/quicktime","size":20,
                "size_label":"20B","path":absolute(&dir.0.join("clip.mov"))}),
        ]
    );
    assert!(path_previews("no media here", Some(root)).is_empty());
}

#[test]
fn file_urls_and_edge_punctuation_resolve() {
    let dir = Dir::new();
    let shot = dir.write("My Shots/a.png", PNG_HEAD);
    let url = format!("file://{}", shot.display().to_string().replace(' ', "%20"));
    let previews = path_previews(&format!("look: {url}."), None);
    assert_eq!(previews.len(), 1, "{previews:?}");
    assert_eq!(previews[0]["filename"], "a.png");
}

#[test]
fn the_sniff_matches_vis_for_each_family() {
    assert_eq!(sniff(b"\xff\xd8\xff\xe0"), Some("image/jpeg"));
    assert_eq!(sniff(b"\xff\xd8\xff\xf7"), None);
    assert_eq!(sniff(PNG_HEAD), Some("image/png"));
    let mut apng = PNG_HEAD[..33].to_vec();
    apng.extend_from_slice(b"\x00\x00\x00\x08acTL\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00");
    assert_eq!(sniff(&apng), None);
    assert_eq!(sniff(b"GIF89a"), Some("image/gif"));
    assert_eq!(sniff(b"RIFF\x00\x00\x00\x00WEBPVP8 "), Some("image/webp"));
    assert_eq!(sniff(b"RIFF\x00\x00\x00\x00WAVEfmt "), Some("audio/wav"));
    assert_eq!(
        sniff(b"\x00\x00\x00\x18ftypheic\x00\x00\x00\x00mif1heic"),
        Some("image/heic")
    );
    assert_eq!(
        sniff(b"\x00\x00\x00\x18ftypmif1\x00\x00\x00\x00mif1avif"),
        Some("image/avif")
    );
    assert_eq!(
        sniff(b"\x00\x00\x00\x14ftypM4A \x00\x00\x00\x00"),
        Some("audio/mp4")
    );
    assert_eq!(
        sniff(b"\x00\x00\x00\x14ftypisom\x00\x00\x00\x00"),
        Some("video/mp4")
    );
    assert_eq!(
        sniff(b"\xef\xbb\xbf<?xml version=\"1.0\"?>\n<!-- x --><svg xmlns=\"\">"),
        Some("image/svg+xml")
    );
    assert_eq!(sniff(b"<html><svg></svg></html>"), None);
    assert_eq!(sniff(b"ID3\x04"), Some("audio/mpeg"));
    assert_eq!(sniff(b"\xff\xf1\x50\x80"), Some("audio/aac"));
    assert_eq!(sniff(b"\xff\xfb\x90\x00"), Some("audio/mpeg"));
    assert_eq!(sniff(b"\xff\xfe\x00\x00"), None);
    assert_eq!(sniff(b"OggS"), Some("audio/ogg"));
    assert_eq!(sniff(b"fLaC"), Some("audio/flac"));
    assert_eq!(sniff(b"#!AMR"), Some("audio/amr"));
    assert_eq!(sniff(b"caff"), Some("audio/x-caf"));
    assert_eq!(sniff(b"FORM\x00\x00\x00\x00AIFF"), Some("audio/aiff"));
    let mut bmp = vec![0_u8; 30];
    bmp[..2].copy_from_slice(b"BM");
    bmp[10] = 54;
    bmp[14] = 40;
    bmp[26] = 1;
    bmp[28] = 24;
    assert_eq!(sniff(&bmp), Some("image/bmp"));
}
