import AppKit
import AuthenticationServices
import Security

// Only these three fields leave AuthenticationServices for the local Rust vault.
struct Transfer: Encodable {
    struct Login: Encodable {
        let url: String
        let username: String
        let password: String
    }

    var logins: [Login] = []
    var skipped = 0

    var prompt: String {
        let noun = logins.count == 1 ? "login" : "logins"
        return "Import \(logins.count) \(noun) into this Space?"
    }

    init(_ accounts: [ASImportableAccount]) throws {
        var size = 0
        for account in accounts {
            for item in account.items {
                guard let urls = item.scope?.urls, urls.count == 1, let url = urls.first,
                      url.scheme?.lowercased() == "https", let host = url.host, !host.isEmpty,
                      !host.contains("*"), url.user == nil, url.password == nil else {
                    skipped += 1
                    continue
                }
                let previous = logins.count
                for case .basicAuthentication(let login) in item.credentials {
                    guard let username = login.userName?.value, let password = login.password?.value,
                          !username.isEmpty, !password.isEmpty else { continue }
                    size += url.absoluteString.utf8.count + username.utf8.count + password.utf8.count + 48
                    guard size <= 16 * 1024 * 1024 else { throw CocoaError(.fileReadTooLarge) }
                    logins.append(Login(url: url.absoluteString, username: username, password: password))
                }
                if previous == logins.count { skipped += 1 }
            }
        }
    }
}

typealias Completion = @convention(block) (NSData?, Int) -> Void

@objc(VisCredentialReceiver)
final class Receiver: NSObject {
    @objc class func isAvailable() -> Bool {
        guard let task = SecTaskCreateFromSelf(nil),
              let plugins = Bundle.main.builtInPlugInsURL,
              let provider = Bundle(url: plugins.appendingPathComponent("VisCredentials.appex")),
              provider.bundleIdentifier == "com.blockether.viscompanion.desktop.credentials"
        else { return false }
        let key = "com.apple.developer.authentication-services.autofill-credential-provider"
        return SecTaskCopyValueForEntitlement(task, key as CFString, nil) as? Bool == true
    }

    @MainActor @objc(receiveInWindow:completion:)
    class func receive(in window: NSWindow, completion: @escaping Completion) {
        guard isAvailable(), window.isVisible, window.attachedSheet == nil,
              Session.current == nil, let delegate = NSApp.delegate else {
            completion(nil, -1)
            return
        }
        Session(window, delegate, completion).start()
    }
}

// Install the handoff handler only while the user is waiting in the selected Space.
// Forward unrelated delegate messages to the desktop host.
@MainActor
private final class Session: NSObject, NSApplicationDelegate {
    static var current: Session?
    private let window: NSWindow
    private let original: NSApplicationDelegate
    private let completion: Completion
    private var alert: NSAlert?
    private var timeout: Task<Void, Never>?
    private var receiving: Task<Void, Never>?

    init(_ window: NSWindow, _ original: NSApplicationDelegate, _ completion: @escaping Completion) {
        self.window = window
        self.original = original
        self.completion = completion
    }

    override func responds(to selector: Selector!) -> Bool {
        super.responds(to: selector) || original.responds(to: selector)
    }

    override func forwardingTarget(for selector: Selector!) -> Any? {
        original.responds(to: selector) ? original : super.forwardingTarget(for: selector)
    }

    func start() {
        Self.current = self
        NSApp.delegate = self
        NotificationCenter.default.addObserver(self, selector: #selector(cancel),
                                                name: NSWindow.willCloseNotification, object: window)
        timeout = Task { [weak self] in
            try? await Task.sleep(for: .seconds(120))
            if !Task.isCancelled { self?.cancel() }
        }
        let wait = NSAlert()
        wait.messageText = "Waiting for a password transfer"
        wait.informativeText = "Start a transfer in a supported password manager and choose Vis within two minutes. Return here to approve the import."
        wait.addButton(withTitle: "Cancel")
        alert = wait
        wait.beginSheetModal(for: window) { [weak self] result in
            if result != .stop { self?.cancel() }
        }
    }

    @objc private func cancel() { finish(nil, 0) }

    private func finish(_ bytes: NSData?, _ status: Int) {
        guard Self.current === self else { return }
        Self.current = nil
        timeout?.cancel()
        receiving?.cancel()
        NotificationCenter.default.removeObserver(self)
        if NSApp.delegate === self { NSApp.delegate = original }
        if let alert, window.attachedSheet === alert.window {
            window.endSheet(alert.window, returnCode: .stop)
        }
        completion(bytes, status)
    }

    func application(_ application: NSApplication, willContinueUserActivityWithType type: String) -> Bool {
        if type == ASCredentialExchangeActivity { return receiving == nil }
        return original.application?(application, willContinueUserActivityWithType: type) ?? false
    }

    func application(_ application: NSApplication, continue activity: NSUserActivity,
                     restorationHandler: @escaping ([NSUserActivityRestoring]) -> Void) -> Bool {
        guard activity.activityType == ASCredentialExchangeActivity else {
            return original.application?(application, continue: activity, restorationHandler: restorationHandler) ?? false
        }
        guard let token = activity.userInfo?[ASCredentialImportToken] as? UUID,
              receiving == nil, Self.current === self else { return false }
        receiving = Task {
            do {
                let data = try await ASCredentialImportManager().importCredentials(token: token)
                guard !Task.isCancelled, Self.current === self else { return }
                let transfer = try Transfer(data.accounts)
                let bytes = try JSONEncoder().encode(transfer)
                guard bytes.count <= 16 * 1024 * 1024 else { throw CocoaError(.fileReadTooLarge) }
                confirm(bytes, prompt: transfer.prompt)
            } catch {
                finish(nil, -1)
            }
        }
        return true
    }

    private func confirm(_ bytes: Data, prompt: String) {
        guard let alert, window.attachedSheet === alert.window else { cancel(); return }
        window.endSheet(alert.window, returnCode: .stop)
        let confirm = NSAlert()
        confirm.messageText = prompt
        confirm.informativeText = "Vis saves passwords on this device. Existing accounts stay unchanged. Other data is skipped."
        confirm.addButton(withTitle: "Cancel")
        confirm.addButton(withTitle: "Import")
        self.alert = confirm
        confirm.beginSheetModal(for: window) { [weak self] result in
            if result == .alertSecondButtonReturn { self?.finish(bytes as NSData, 1) }
            else { self?.cancel() }
        }
    }
}
