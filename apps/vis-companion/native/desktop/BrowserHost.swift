// Vis Browser runs a single read-only search job from its local SDK host.
// Scans have no window. The user can explicitly sign in once in a separate run.
import AppKit
import WebKit

struct SearchJob: Decodable {
    let profile: UUID
    let urls: [URL]
    let reader: String
}

func finish<T: Encodable>(_ value: T) -> Never {
    if let data = try? JSONEncoder().encode(value) {
        FileHandle.standardOutput.write(data)
    }
    exit(0)
}

@available(macOS 14, *)
@MainActor
final class BrowserHost: NSObject, WKNavigationDelegate {
    let page: WKWebView
    let job: SearchJob
    var pages: [[String]] = []
    var status = 0
    var navigationError: Int?
    func webView(_ view: WKWebView, didFailProvisionalNavigation navigation: WKNavigation!, withError error: Error) {
        navigationError = (error as NSError).code
    }

    func webView(_ view: WKWebView, didFail navigation: WKNavigation!, withError error: Error) {
        navigationError = (error as NSError).code
    }

    func webView(_ view: WKWebView, decidePolicyFor response: WKNavigationResponse,
                 decisionHandler: @escaping (WKNavigationResponsePolicy) -> Void) {
        if response.isForMainFrame { status = (response.response as? HTTPURLResponse)?.statusCode ?? 0 }
        decisionHandler(.allow)
    }

    var failures: [String] = []

    init(_ job: SearchJob) {
        self.job = job
        let config = WKWebViewConfiguration()
        config.websiteDataStore = WKWebsiteDataStore(forIdentifier: job.profile)
        config.preferences.javaScriptCanOpenWindowsAutomatically = false
        config.preferences.inactiveSchedulingPolicy = .none
        page = WKWebView(frame: CGRect(x: 0, y: 0, width: 1280, height: 900), configuration: config)
        super.init()
        page.navigationDelegate = self
    }

    func webView(_ view: WKWebView, decidePolicyFor action: WKNavigationAction,
                 decisionHandler: @escaping (WKNavigationActionPolicy) -> Void) {
        guard let url = action.request.url, url.scheme == "https", url.host == "x.com",
              url.port == nil, url.user == nil, url.password == nil, action.targetFrame?.isMainFrame == true else {
            decisionHandler(.cancel)
            return
        }
        decisionHandler(.allow)
    }

    func read(_ expression: String) async throws -> String {
        try await withCheckedThrowingContinuation { continuation in
            page.evaluateJavaScript("JSON.stringify(" + expression + ")", in: nil, in: .defaultClient) { result in
                continuation.resume(with: result.map { $0 as? String ?? "[]" })
            }
        }
    }

    func scan(_ url: URL) async throws -> [String] {
        let start = ContinuousClock.now
        navigationError = nil
        status = 0
        page.load(URLRequest(url: url))
        var batches: [String] = []
        while start.duration(to: .now) < .seconds(32) {
            try await Task.sleep(nanoseconds: 1_000_000_000)
            if navigationError != nil { throw Failure.navigation }
            if status >= 400 { throw Failure.http }
            guard !page.isLoading, let location = page.url, location.host == "x.com" else { continue }
            if location.path.hasPrefix("/i/flow/login") || location.path == "/login"
                || location.path.hasPrefix("/i/jf/onboarding/") { throw Failure.login }
            let login = try await read("""
            !!document.querySelector('[data-testid="loginButton"],a[href^="/i/flow/login"],a[href="/login"],input[autocomplete="username"]')
            """)
            if login == "true" { throw Failure.login }
            if try await read("!!document.querySelector('[data-testid=error-detail], [data-testid=errorPage]')") == "true" { throw Failure.site }
            if location.path != "/search" {
                if start.duration(to: .now) > .seconds(7) { throw Failure.redirect }
                continue
            }
            let query = URLComponents(url: location, resolvingAgainstBaseURL: false)?.queryItems?.first { $0.name == "q" }
            let expected = URLComponents(url: url, resolvingAgainstBaseURL: false)?.queryItems?.first { $0.name == "q" }
            guard query == expected else { continue }
            let rows = try await read(job.reader)
            if rows == "[]" && batches.isEmpty {
                continue
            }
            batches.append(rows)
            if batches.count == 6 { break }
            _ = try await read("window.scrollBy(0,innerHeight * 0.85)")
        }
        if batches.isEmpty { throw Failure.empty }
        return batches
    }

    enum Failure: String, Error {
        case redirect = "Search redirected"
        case navigation = "Navigation failed"
        case site = "X displayed an error"
        case http = "X returned HTTP"
        case login = "X sign-in required in this Vis Browser profile"
        case empty = "No readable X results"
    }

    func run() async {
        for url in job.urls {
            do { pages.append(try await scan(url)) }
            catch {
                let message = (error as? Failure)?.rawValue ?? "WebKit could not load search results"
                var detail = "HTTP \(status)"
                if let code = navigationError { detail = "WK error \(code)" }
                if let loc = page.url, loc.host == "x.com" {
                    detail += loc.path == "/search" ? ", search" : ", redirected"
                }
                failures.append("\(message) (\(detail))")
                pages.append([])
            }
        }
        if failures.count == 2 { finish("PL: " + failures[0] + " / EN: " + failures[1]) }
        finish(pages)
    }
}

if #available(macOS 14, *) {
    guard let job = try? JSONDecoder().decode(SearchJob.self, from: FileHandle.standardInput.readDataToEndOfFile()) else {
        finish("Invalid browser job")
    }
    guard job.urls.count == 2, job.urls.allSatisfy({ $0.scheme == "https" && $0.host == "x.com" && $0.path == "/search" }) else {
        finish("Invalid X search")
    }
    let app = NSApplication.shared
    if CommandLine.arguments.dropFirst().first == "--sign-in" {
        app.setActivationPolicy(.accessory)
        let config = WKWebViewConfiguration()
        config.websiteDataStore = WKWebsiteDataStore(forIdentifier: job.profile)
        let page = WKWebView(frame: .zero, configuration: config)
        let window = NSWindow(contentRect: NSRect(x: 0, y: 0, width: 720, height: 800),
                              styleMask: [.titled, .closable, .resizable], backing: .buffered, defer: false)
        window.title = "Vis Browser — x.com — Close after signing in"
        window.contentView = page
        window.center()
        window.isReleasedWhenClosed = false
        _ = NotificationCenter.default.addObserver(forName: NSWindow.willCloseNotification,
                                                   object: window, queue: .main) { _ in finish("Closed") }
        window.makeKeyAndOrderFront(nil)
        app.activate()
        page.load(URLRequest(url: URL(string: "https://x.com/i/flow/login")!))
    } else {
        app.setActivationPolicy(.prohibited)
        Task { @MainActor in await BrowserHost(job).run() }
    }
    app.run()
} else { finish("Vis Browser requires macOS 14 or later") }
