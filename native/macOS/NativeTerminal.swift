import AppKit
import SwiftUI
import TolglowSensorCore
#if canImport(GhosttyTerminal)
import GhosttyTerminal
#endif

/// The window's native Ghostty pane (#1335): a second view of a shell session
/// the JVM owns. The page's Terminal pane opens the session; "Native pane"
/// there, or ⌃`, shows it here. Output comes from the session's byte cursor,
/// keystrokes and resizes go back through `/api/terminal/*`, so closing the pane
/// leaves the shell running and the web view takes it back.
@MainActor
final class NativeTerminal: ObservableObject {
    /// Whether this build links the Ghostty surface. Without it the pane says so.
    static let available: Bool = {
        #if canImport(GhosttyTerminal)
        true
        #else
        false
        #endif
    }()

    @Published private(set) var sessionId: String?
    @Published var visible = false { didSet { if visible != oldValue { announce() } } }
    weak var page: TerminalPageBridge?
    private var origin: URL?

    func bind(origin: URL) { self.origin = origin }

    /// The page asked to show `sessionId` here.
    func show(sessionId: String) {
        guard !sessionId.isEmpty, sessionId.count <= 128 else { return }
        if self.sessionId != sessionId {
            if visible { announce(open: false) }
            self.sessionId = sessionId
        }
        visible = true
        announce()
    }

    func toggle() { if sessionId != nil { visible.toggle() } }

    func client() -> ShellSessionClient? {
        guard let origin, let sessionId else { return nil }
        return ShellSessionClient(origin: origin, sessionId: sessionId)
    }

    /// Tell the page whether this pane shows its session, so the web view stops
    /// or resumes sizing the PTY.
    private func announce(open: Bool? = nil) {
        guard let sessionId else { return }
        let detail: [String: Any] = ["sessionId": sessionId, "open": open ?? visible]
        guard let data = try? JSONSerialization.data(withJSONObject: detail),
              let json = String(data: data, encoding: .utf8) else { return }
        page?.evaluate("window.dispatchEvent(new CustomEvent('tolglow-native-terminal', {detail: \(json)}))")
    }
}

/// The page side the pane talks back to; StudioPage implements it.
@MainActor
protocol TerminalPageBridge: AnyObject {
    func evaluate(_ script: String)
}

/// HTTP client for one JVM shell session on the window's loopback origin.
final class ShellSessionClient: @unchecked Sendable {
    let origin: URL
    let sessionId: String
    private let session: URLSession
    private let inputQueue = DispatchQueue(label: "tolglow.native-terminal.input")
    private var reader: Task<Void, Never>?

    init(origin: URL, sessionId: String) {
        self.origin = origin
        self.sessionId = sessionId
        let configuration = URLSessionConfiguration.ephemeral
        configuration.timeoutIntervalForRequest = 10
        session = URLSession(configuration: configuration)
    }

    deinit { reader?.cancel() }

    /// Read the session from its first retained byte, then follow it. History
    /// arrives with `replay` set. Polls quickly while output flows and backs off
    /// to 50 ms when idle; stops when the shell ends or `stop()` is called.
    func follow(_ deliver: @escaping @MainActor (ShellOutputDelivery) -> Void,
                ended: @escaping @MainActor (String) -> Void) {
        reader?.cancel()
        reader = Task { [session, origin, sessionId] in
            var cursor = ShellOutputCursor(sessionId: sessionId)
            var idle: UInt64 = 0
            while !Task.isCancelled {
                var components = URLComponents(url: origin.appendingPathComponent("api/terminal"), resolvingAgainstBaseURL: false)!
                components.queryItems = [URLQueryItem(name: "session-id", value: sessionId),
                                         URLQueryItem(name: "cursor", value: String(cursor.cursor))]
                do {
                    let (data, response) = try await session.data(from: components.url!)
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else {
                        await ended("The shell session is no longer available.")
                        return
                    }
                    let page = try JSONDecoder().decode(ShellOutputPage.self, from: data)
                    if let delivery = cursor.accept(page) {
                        if !delivery.bytes.isEmpty || delivery.dropped { await deliver(delivery) }
                        if delivery.more { idle = 0; continue }
                    }
                    if !page.running {
                        await ended("The shell ended.")
                        return
                    }
                    idle = page.data.isEmpty ? min(idle + 1, 10) : 0
                } catch is CancellationError {
                    return
                } catch {
                    idle = 10
                }
                try? await Task.sleep(nanoseconds: 5_000_000 * idle)
            }
        }
    }

    func stop() { reader?.cancel(); reader = nil }

    /// Keystrokes and pastes, in order, in bounded chunks.
    func send(_ data: Data) {
        for chunk in ShellInput.chunks(data) {
            post("input", ["data": chunk.base64EncodedString()])
        }
    }

    func resize(columns: Int, rows: Int) {
        guard (2...200).contains(rows), (10...400).contains(columns) else { return }
        post("resize", ["rows": rows, "cols": columns])
    }

    private func post(_ operation: String, _ body: [String: Any]) {
        var request = URLRequest(url: origin.appendingPathComponent("api/terminal/\(operation)"))
        request.httpMethod = "POST"
        request.setValue("application/json", forHTTPHeaderField: "Content-Type")
        var payload = body
        payload["session-id"] = sessionId
        request.httpBody = try? JSONSerialization.data(withJSONObject: payload)
        // One request at a time keeps input bytes and resizes in the order typed.
        inputQueue.async { [session] in
            let done = DispatchSemaphore(value: 0)
            session.dataTask(with: request) { _, _, _ in done.signal() }.resume()
            _ = done.wait(timeout: .now() + 10)
        }
    }
}

/// The pane's content: the Ghostty surface when linked, else a notice.
struct NativeTerminalPane: NSViewRepresentable {
    @ObservedObject var terminal: NativeTerminal

    func makeCoordinator() -> Coordinator { Coordinator() }

    func makeNSView(context: Context) -> NSView {
        let container = NSView()
        container.wantsLayer = true
        container.layer?.backgroundColor = NSColor(srgbRed: 0x26 / 255, green: 0x25 / 255, blue: 0x25 / 255, alpha: 1).cgColor
        return container
    }

    func updateNSView(_ container: NSView, context: Context) {
        context.coordinator.attach(terminal.visible ? terminal.client() : nil, in: container)
    }

    static func dismantleNSView(_ container: NSView, coordinator: Coordinator) {
        coordinator.attach(nil, in: container)
    }

    @MainActor
    final class Coordinator: NSObject {
        private var client: ShellSessionClient?
        #if canImport(GhosttyTerminal)
        private var session: InMemoryTerminalSession?
        private let replaying = ReplayGate()
        #endif

        func attach(_ next: ShellSessionClient?, in container: NSView) {
            guard next?.sessionId != client?.sessionId || (next == nil) != (client == nil) else { return }
            client?.stop()
            container.subviews.forEach { $0.removeFromSuperview() }
            client = next
            guard let client else { return }
            #if canImport(GhosttyTerminal)
            let session = InMemoryTerminalSession(
                write: { [replaying, weak client] data in
                    // Replies to queries in replayed history: the shell asked an earlier view.
                    guard !replaying.isOpen else { return }
                    client?.send(data)
                },
                resize: { [weak client] viewport in client?.resize(columns: Int(viewport.columns), rows: Int(viewport.rows)) })
            self.session = session
            let view = TerminalView(frame: container.bounds)
            view.autoresizingMask = [.width, .height]
            let controller = TerminalController(configuration: .default)
            controller.setTerminalConfiguration(Self.bruvbox)
            view.controller = controller
            view.configuration = TerminalSurfaceOptions(backend: .inMemory(session))
            container.addSubview(view)
            container.window?.makeFirstResponder(view)
            client.follow({ [replaying, weak session] delivery in
                guard let session else { return }
                if delivery.dropped { session.receive("\r\n\u{1b}[33m[Earlier terminal output expired]\u{1b}[0m\r\n") }
                guard delivery.replay else { session.receive(delivery.bytes); return }
                // libghostty-spm 1.5.2 has no replay entry point. Parse history with
                // the gate open, wait until its writeback (DA, DECRPM, OSC replies)
                // has been produced, then close the gate.
                replaying.isOpen = true
                session.receive(delivery.bytes)
                session.waitForPendingOutput()
                replaying.isOpen = false
            }, ended: { [weak session] _ in session?.finish(exitCode: 0, runtimeMilliseconds: 0) })
            #else
            let label = NSTextField(labelWithString: "This build has no native Ghostty surface. The shell stays in Studio's Terminal pane.")
            label.textColor = NSColor(srgbRed: 0xf0 / 255, green: 0xe3 / 255, blue: 0xba / 255, alpha: 1)
            label.frame = container.bounds.insetBy(dx: 16, dy: 16)
            label.autoresizingMask = [.width, .height]
            container.addSubview(label)
            #endif
        }

        #if canImport(GhosttyTerminal)
        /// Bruvbox, as resources/studio/bruvbox.css and the web terminal use it.
        static let bruvbox: TerminalConfiguration = {
            let palette = ["#191818", "#d18479", "#b4b88d", "#dabd7a", "#7692ab", "#bd979d", "#91b8a4", "#d5c4a1",
                           "#605c57", "#d18479", "#b4b88d", "#dabd7a", "#80a0b3", "#bd979d", "#91b8a4", "#f0e3ba"]
            var config = TerminalConfiguration.default
                .background("#262525")
                .foreground("#f0e3ba")
                .cursorColor("#f0e3ba")
                .selectionBackground("#46494c")
            for (index, color) in palette.enumerated() { config = config.palette(index, color: color) }
            return config
        }()
        #endif
    }
}

/// A flag the surface's write callback reads from any thread.
final class ReplayGate: @unchecked Sendable {
    private let lock = NSLock()
    private var open = false
    var isOpen: Bool {
        get { lock.lock(); defer { lock.unlock() }; return open }
        set { lock.lock(); open = newValue; lock.unlock() }
    }
}

extension StudioPage: TerminalPageBridge {}
