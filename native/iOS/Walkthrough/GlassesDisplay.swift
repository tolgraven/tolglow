import SwiftUI
import UIKit
import WebKit

/// The window on XR glasses (or any external display) for the walkthrough
/// (#1256). Without it iOS mirrors the phone screen, pillarboxed. An
/// external-display scene gets the glasses' own modes, so Studio's
/// `/walkthrough` page fills them at native resolution. Only while the
/// walkthrough runs and the app is in the foreground; otherwise iOS mirrors.
@MainActor final class WalkthroughController: ObservableObject {
    static let shared = WalkthroughController()
    let tracker = HeadPoseTracker()
    @Published private(set) var displayStatus = "Connect the glasses over USB-C"
    @Published private(set) var modes: [String] = []
    @Published private(set) var active = false
    @Published var diagonalFOV = UserDefaults.standard.object(forKey: "walkthrough-diagonal-fov") as? Double ?? 58 {
        didSet { UserDefaults.standard.set(diagonalFOV, forKey: "walkthrough-diagonal-fov") }
    }
    @Published var mount = HeadMount(rawValue: UserDefaults.standard.string(forKey: "walkthrough-mount") ?? "") ?? .landscape {
        didSet { UserDefaults.standard.set(mount.rawValue, forKey: "walkthrough-mount"); tracker.mount = mount }
    }
    private var origin: URL?
    private var scene: UIWindowScene?
    private var window: UIWindow?
    private var webView: WKWebView?
    private var navigation: OwnedStudioWebView.Coordinator?
    // One pose evaluation in flight; newer poses replace the pending one.
    private var inFlight = false
    private var pending: HeadPose??

    private init() {
        tracker.mount = mount
        // ARKit delegates on the main queue (HeadPoseTracker sets delegateQueue).
        tracker.onPose = { [weak self] pose in MainActor.assumeIsolated { self?.send(pose) } }
    }

    func start(origin: URL) {
        self.origin = origin; active = true
        tracker.start(); present()
    }

    func stop() {
        guard active else { return }
        send(nil); tracker.stop(); active = false
        tearDown()
        displayStatus = scene == nil ? "Connect the glasses over USB-C" : "Glasses mirror the phone again"
    }

    func attach(_ scene: UIWindowScene) {
        self.scene = scene
        let screen = scene.screen
        modes = screen.availableModes.map { "\(Int($0.size.width))×\(Int($0.size.height))" }
        print("Walkthrough display modes: \(modes.joined(separator: ", ")); preferred \(screen.preferredMode.map { "\($0.size)" } ?? "none")")
        present()
    }

    func detach(_ scene: UIWindowScene) {
        guard self.scene === scene else { return }
        tearDown(); self.scene = nil; modes = []
        displayStatus = "Glasses disconnected"
    }

    /// The largest mono mode. Side-by-side 3D modes (aspect > 2) need a stereo renderer.
    static func monoMode(_ modes: [UIScreenMode]) -> UIScreenMode? {
        modes.filter { $0.size.height > 0 && $0.size.width / $0.size.height <= 2 }
            .max { $0.size.width * $0.size.height < $1.size.width * $1.size.height }
    }

    private func present() {
        guard active, window == nil, let scene, let origin else {
            if active && scene == nil { displayStatus = "Connect the glasses over USB-C" }
            return
        }
        let screen = scene.screen
        if let mode = Self.monoMode(screen.availableModes), mode != screen.currentMode { screen.currentMode = mode }
        screen.overscanCompensation = .none
        let configuration = WKWebViewConfiguration()
        configuration.defaultWebpagePreferences.allowsContentJavaScript = true
        let view = WKWebView(frame: scene.coordinateSpace.bounds, configuration: configuration)
        view.isOpaque = true; view.backgroundColor = .black; view.scrollView.isScrollEnabled = false
        view.scrollView.contentInsetAdjustmentBehavior = .never
        let navigation = OwnedStudioWebView.Coordinator(origin: origin, status: Binding(get: { "" }, set: { [weak self] text in
            MainActor.assumeIsolated { if !text.isEmpty { self?.displayStatus = text } }
        }))
        view.navigationDelegate = navigation
        let controller = UIViewController(); controller.view = view
        let window = UIWindow(windowScene: scene); window.rootViewController = controller; window.isHidden = false
        self.window = window; self.webView = view; self.navigation = navigation
        view.load(URLRequest(url: origin.appendingPathComponent("walkthrough")))
        let size = screen.currentMode?.size ?? .zero
        displayStatus = "Glasses: \(Int(size.width))×\(Int(size.height)) at up to \(screen.maximumFramesPerSecond) Hz"
    }

    private func tearDown() {
        navigation?.active = false
        webView?.stopLoading(); webView?.navigationDelegate = nil
        window?.isHidden = true
        window = nil; webView = nil; navigation = nil; pending = nil; inFlight = false
    }

    private func send(_ pose: HeadPose?) {
        guard let webView else { return }
        if inFlight { pending = .some(pose); return }
        inFlight = true
        webView.evaluateJavaScript(Self.script(pose, diagonalFOV: diagonalFOV)) { [weak self] _, _ in
            Task { @MainActor in
                guard let self else { return }
                self.inFlight = false
                if let next = self.pending { self.pending = nil; self.send(next) }
            }
        }
    }

    /// One-way: the page receives a pose event and gets no native capability back.
    static func script(_ pose: HeadPose?, diagonalFOV: Double) -> String {
        let detail: String
        if let pose {
            let p = pose.position, q = pose.orientation.vector
            detail = "{\"position\":[\(p.x),\(p.y),\(p.z)],\"orientation\":[\(q.x),\(q.y),\(q.z),\(q.w)],\"diagonal-fov\":\(diagonalFOV)}"
        } else { detail = "null" }
        return "window.dispatchEvent(new CustomEvent('tolglow:head-pose',{detail:\(detail)}))"
    }
}

final class GlassesSceneDelegate: NSObject, UIWindowSceneDelegate {
    func scene(_ scene: UIScene, willConnectTo session: UISceneSession, options connectionOptions: UIScene.ConnectionOptions) {
        guard let scene = scene as? UIWindowScene else { return }
        MainActor.assumeIsolated { WalkthroughController.shared.attach(scene) }
    }
    func sceneDidDisconnect(_ scene: UIScene) {
        guard let scene = scene as? UIWindowScene else { return }
        MainActor.assumeIsolated { WalkthroughController.shared.detach(scene) }
    }
}

/// SwiftUI keeps the app's own scenes; only external displays get the glasses delegate.
final class PhoneAppDelegate: NSObject, UIApplicationDelegate {
    func application(_ application: UIApplication, configurationForConnecting session: UISceneSession,
                     options: UIScene.ConnectionOptions) -> UISceneConfiguration {
        guard session.role == .windowExternalDisplayNonInteractive else { return session.configuration }
        let configuration = UISceneConfiguration(name: "Glasses", sessionRole: session.role)
        configuration.delegateClass = GlassesSceneDelegate.self
        return configuration
    }
}
