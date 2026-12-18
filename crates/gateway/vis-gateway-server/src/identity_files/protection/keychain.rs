//! macOS Data Protection Keychain only. Requires a signed, entitled host.
use super::{Platform, Slot, StoreError, Vault, WrappingKey};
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
    static kSecAttrAccessible: CFStringRef;
}
fn string(s: CFStringRef) -> CFString {
    // SAFETY: private callers pass only framework CFString constants.
    unsafe { CFString::wrap_under_get_rule(s) }
}
pub(super) fn query(
    platform: &Platform,
    slot: Slot,
    material: Option<&[u8]>,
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
        pairs.push(match material {
            Some(bytes) => (
                string(kSecValueData),
                CFData::from_buffer(bytes).as_CFType(),
            ),
            None => (string(kSecReturnData), CFBoolean::true_value().as_CFType()),
        });
        CFDictionary::from_CFType_pairs(&pairs)
    }
}
impl Vault for Platform {
    fn find(&self, slot: Slot) -> Result<Option<WrappingKey>, StoreError> {
        let mut result: CFTypeRef = std::ptr::null();
        let attrs = query(self, slot, None);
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
        let data = item.downcast::<CFData>().ok_or(StoreError::Corrupt)?;
        if data.len() != 32 {
            return Err(StoreError::Corrupt);
        }
        WrappingKey::import(data.bytes().to_vec()).map(Some)
    }
    fn insert(&self, slot: Slot, key: &[u8]) -> Result<(), StoreError> {
        let attrs = query(self, slot, Some(key));
        // SAFETY: attributes live across the call. No result requested.
        match unsafe { SecItemAdd(attrs.as_concrete_TypeRef(), std::ptr::null_mut()) } {
            0 => Ok(()),
            code if code == errSecDuplicateItem => Err(StoreError::Conflict),
            _ => Err(StoreError::Locked),
        }
    }
}
