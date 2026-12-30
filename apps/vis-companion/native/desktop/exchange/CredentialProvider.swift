import AuthenticationServices

// The extension advertises exchange only. The containing app receives the
// authorized transfer. The extension has no access to the Vis vault.
@objc(VisCredentialProvider)
final class CredentialProvider: ASCredentialProviderViewController {
    override func prepareCredentialList(for serviceIdentifiers: [ASCredentialServiceIdentifier]) {
        extensionContext.cancelRequest(withError: ASExtensionError(.userCanceled))
    }
}
