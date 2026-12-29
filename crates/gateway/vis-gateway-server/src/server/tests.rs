use super::*;
use vis_gateway_core::Header;

#[test]
fn a_store_that_is_away_for_a_moment_is_not_lost() {
    let mut watch = StoreWatch::default();
    let mut lost_after = |looks: &[bool]| {
        looks.iter().for_each(|is_missing| watch.look(*is_missing));
        watch.is_lost()
    };
    assert!(!lost_after(&[false, true, true, true, false]));
    assert!(!lost_after(&[true, true, true]));
    assert!(lost_after(&[true]));
}

#[test]
fn credential_headers_must_be_single_and_readable() {
    for name in [
        Header::Authorization.name(),
        Header::GatewaySecret.name(),
        Header::ClientId.name(),
    ] {
        let mut headers = hyper::HeaderMap::new();
        headers.insert(name, "one".parse().unwrap());
        assert!(!ambiguous_credentials(&headers));
        headers.append(name, "one".parse().unwrap());
        assert!(ambiguous_credentials(&headers));
        headers.insert(
            name,
            hyper::header::HeaderValue::from_bytes(&[0xff]).unwrap(),
        );
        assert!(ambiguous_credentials(&headers));
    }
}
