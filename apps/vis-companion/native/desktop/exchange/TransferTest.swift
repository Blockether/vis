import AuthenticationServices
import Foundation

// Compiled only by the packaging check. Never initiate a transfer.
@main
struct TransferTest {
    static func main() throws {
        let id = Data([1])
        let credentials: [ASImportableCredential] = [.basicAuthentication(.init(
            userName: .init(id: nil, fieldType: .string, value: "example"),
            password: .init(id: nil, fieldType: .concealedString, value: "fixture")
        ))]
        func item(_ urls: [String], credentials: [ASImportableCredential]) -> ASImportableItem {
            ASImportableItem(id: id, created: Date(), lastModified: Date(), title: "excluded",
                             scope: .init(urls: urls.map { URL(string: $0)! }), credentials: credentials)
        }
        let site = "https://example.invalid"
        let account = ASImportableAccount(id: id, userName: "excluded", email: "excluded",
            collections: [], items: [
                item([site], credentials: credentials),
                item([site], credentials: []),
                item([site, "https://other.invalid"], credentials: credentials),
                item(["http://example.invalid"], credentials: credentials),
                item(["https://*.example.invalid"], credentials: credentials),
                item(["https://a@example.invalid"], credentials: credentials),
            ])
        let transfer = try Transfer([account])
        precondition(transfer.skipped == 5 && transfer.logins.count == 1)
        precondition(transfer.prompt == "Import 1 login into this Space?")
        let pair = try Transfer([account, account])
        precondition(pair.prompt == "Import 2 logins into this Space?")
        let bytes = try JSONEncoder().encode(transfer)
        let text = String(decoding: bytes, as: UTF8.self)
        precondition(text.contains("fixture") && !text.contains("excluded"))
        precondition(!Receiver.isAvailable())
        precondition(ASCredentialExchangeActivity == "ASCredentialExchangeActivity")
    }
}
