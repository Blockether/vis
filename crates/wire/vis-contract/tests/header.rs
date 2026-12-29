//! The header names of the contract are the ones that the code uses.
use serde_json::Value;
use vis_contract::header::Header;

#[test]
fn a_lost_lease_has_the_header_of_the_contract() {
    let text = include_str!("../../../../contract/schema/gateway.json");
    let schema: Value = serde_json::from_str(text).unwrap();
    let lease = &schema["x-vis-client-lease"]["unknown_header"];
    assert_eq!(*lease, Header::LeaseUnknown.name());
}
