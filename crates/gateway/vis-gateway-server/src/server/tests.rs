use super::*;

#[test]
fn credential_headers_must_be_single_and_readable() {
    for name in ["authorization", "x-vis-gateway-secret", "x-vis-client-id"] {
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
