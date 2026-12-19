//! macOS Data Protection Keychain only. Requires a signed, entitled host.
use super::{Item, Platform, Slot, StoreError, Vault, WrappingKey};
use core_foundation::{
    base::{CFType, CFTypeRef, TCFType},
    boolean::CFBoolean,
    data::CFData,
    dictionary::CFDictionary,
    string::{CFString, CFStringRef},
};
use security_framework_sys::{
    access_control::kSecAttrAccessibleWhenUnlockedThisDeviceOnly,
    base::{errSecDuplicateItem, errSecItemNotFound},
    item::*,
    keychain_item::{SecItemAdd, SecItemCopyMatching},
};

unsafe extern "C" {
    static kSecUseAuthenticationUIFail: CFStringRef;
    static kSecValuePersistentRef: CFStringRef;
    static kSecAttrAccessible: CFStringRef;
}
fn string(s: CFStringRef) -> CFString {
    // SAFETY: private callers pass only framework CFString constants.
    unsafe { CFString::wrap_under_get_rule(s) }
}
#[derive(Clone, Copy)]
pub(super) enum Request<'a> {
    #[cfg(feature = "identity-bootstrap")]
    Presence,
    Read,
    Insert(&'a [u8]),
}

pub(super) fn query(
    platform: &Platform,
    slot: Slot,
    request: Request<'_>,
) -> CFDictionary<CFString, CFType> {
    let service = match slot.owner {
        super::Custodian::Gateway => "vis.identity.gateway",
        super::Custodian::Human => "vis.identity.human",
    };
    let account = format!("{:02x?}", slot.id);
    // SAFETY: immutable Security.framework constants have process lifetime.
    unsafe {
        let mut pairs = vec![
            (
                string(kSecClass),
                string(kSecClassGenericPassword).as_CFType(),
            ),
            (
                string(kSecAttrAccessGroup),
                CFString::new(&platform.group).as_CFType(),
            ),
            (string(kSecAttrService), CFString::new(service).as_CFType()),
            (string(kSecAttrAccount), CFString::new(&account).as_CFType()),
            (
                string(kSecUseDataProtectionKeychain),
                CFBoolean::true_value().as_CFType(),
            ),
            (
                string(kSecAttrSynchronizable),
                CFBoolean::false_value().as_CFType(),
            ),
            (
                string(kSecAttrAccessible),
                string(kSecAttrAccessibleWhenUnlockedThisDeviceOnly).as_CFType(),
            ),
            (
                string(kSecUseAuthenticationUI),
                string(kSecUseAuthenticationUIFail).as_CFType(),
            ),
        ];
        match request {
            #[cfg(feature = "identity-bootstrap")]
            Request::Presence => {}
            Request::Insert(bytes) => pairs.push((
                string(kSecValueData),
                CFData::from_buffer(bytes).as_CFType(),
            )),
            Request::Read => {
                // Return both from a single snapshot, never two lookups.
                for field in [kSecReturnData, kSecReturnPersistentRef] {
                    pairs.push((string(field), CFBoolean::true_value().as_CFType()));
                }
            }
        }
        CFDictionary::from_CFType_pairs(&pairs)
    }
}
fn decode(item: &CFType) -> Result<Item, StoreError> {
    let dictionary = item.downcast::<CFDictionary>().ok_or(StoreError::Corrupt)?;
    let field = |key: CFStringRef| {
        let value = dictionary
            .find(string(key).as_CFTypeRef())
            .ok_or(StoreError::Corrupt)?;
        // SAFETY: Security returns a CF dictionary with retained CF values.
        unsafe { CFType::wrap_under_get_rule(*value) }
            .downcast::<CFData>()
            .ok_or(StoreError::Corrupt)
    };
    // SAFETY: immutable Security.framework constants.
    let (data, reference) = unsafe { (field(kSecValueData)?, field(kSecValuePersistentRef)?) };
    if data.len() != 32 || reference.is_empty() {
        return Err(StoreError::Corrupt);
    }
    Ok(Item {
        key: WrappingKey::import(data.bytes().to_vec())?,
        reference: zeroize::Zeroizing::new(reference.bytes().to_vec()),
    })
}
#[cfg(test)]
#[test]
fn startup_queries_forbid_authentication_ui() {
    use super::Custodian;
    let platform = Platform::private_group("A123456789.org.example.vis").unwrap();
    // SAFETY: immutable framework constants. Inspect attributes, never call Keychain.
    let (ui, fail) = unsafe {
        (
            string(kSecUseAuthenticationUI),
            string(kSecUseAuthenticationUIFail),
        )
    };
    for owner in [Custodian::Gateway, Custodian::Human] {
        let slot = Slot { owner, id: [7; 32] };
        for request in [
            #[cfg(feature = "identity-bootstrap")]
            Request::Presence,
            Request::Read,
            Request::Insert(&[42; 32]),
        ] {
            let attrs = query(&platform, slot, request);
            assert_eq!(attrs.get(&ui).downcast::<CFString>().unwrap(), fail);
        }
    }
}

#[cfg(test)]
#[test]
fn data_and_persistent_reference_are_required_together() {
    // SAFETY: immutable Security.framework constants. No Keychain calls.
    let (data, reference) = unsafe { (string(kSecValueData), string(kSecValuePersistentRef)) };
    let key = CFData::from_buffer(&[7; 32]);
    let only_key = CFDictionary::from_CFType_pairs(&[(data.clone(), key.clone())]);
    assert!(matches!(
        decode(&only_key.as_CFType()),
        Err(StoreError::Corrupt)
    ));
    for bytes in [b"".as_slice(), b"item"] {
        let fields = CFDictionary::from_CFType_pairs(&[
            (data.clone(), key.clone()),
            (reference.clone(), CFData::from_buffer(bytes)),
        ]);
        let result = decode(&fields.as_CFType());
        if bytes.is_empty() {
            assert!(matches!(result, Err(StoreError::Corrupt)));
        } else {
            assert_eq!(result.unwrap().reference.as_slice(), bytes);
        }
    }
}

#[cfg(feature = "identity-bootstrap")]
fn absent(status: i32) -> Result<(), StoreError> {
    if status == errSecItemNotFound {
        Ok(())
    } else {
        Err(StoreError::Locked)
    }
}

#[cfg(all(test, feature = "identity-bootstrap"))]
#[test]
fn presence_requests_no_material_and_only_not_found_allows_disabled() {
    let platform = Platform::private_group("A123456789.org.example.vis").unwrap();
    let slot = Slot {
        owner: super::Custodian::Gateway,
        id: [7; 32],
    };
    let attrs = query(&platform, slot, Request::Presence);
    // SAFETY: immutable framework constants. No Keychain operations.
    let fields = unsafe { [kSecReturnData, kSecReturnPersistentRef, kSecValueData] };
    for field in fields {
        assert!(!attrs.contains_key(&string(field)));
    }
    assert_eq!(absent(errSecItemNotFound), Ok(()));
    // Found, locked/auth failed, missing entitlement, interaction not allowed, unknown.
    for status in [0, -25293, -34018, -25308, -1] {
        assert_eq!(absent(status), Err(StoreError::Locked));
    }
}

impl Vault for Platform {
    #[cfg(feature = "identity-bootstrap")]
    fn namespace(&self) -> &str {
        &self.group
    }
    #[cfg(feature = "identity-bootstrap")]
    fn require_absent(&self, slot: Slot) -> Result<(), StoreError> {
        let attrs = query(self, slot, Request::Presence);
        // SAFETY: the query requests no results; only OSStatus is needed.
        let status =
            unsafe { SecItemCopyMatching(attrs.as_concrete_TypeRef(), std::ptr::null_mut()) };
        absent(status)
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        let mut result: CFTypeRef = std::ptr::null();
        let attrs = query(self, slot, Request::Read);
        // SAFETY: valid query and writable out pointer for a retained object.
        let status = unsafe { SecItemCopyMatching(attrs.as_concrete_TypeRef(), &mut result) };
        if status == errSecItemNotFound {
            return Ok(None);
        }
        if status != 0 || result.is_null() {
            return Err(StoreError::Locked);
        }
        // SAFETY: CopyMatching returned a non-null owned CF object on success.
        let item = unsafe { CFType::wrap_under_create_rule(result) };
        decode(&item).map(Some)
    }
    fn insert(&self, slot: Slot, key: &[u8]) -> Result<(), StoreError> {
        let attrs = query(self, slot, Request::Insert(key));
        // SAFETY: attributes live across the call. No result requested.
        match unsafe { SecItemAdd(attrs.as_concrete_TypeRef(), std::ptr::null_mut()) } {
            0 => Ok(()),
            code if code == errSecDuplicateItem => Err(StoreError::Conflict),
            _ => Err(StoreError::Locked),
        }
    }
}
