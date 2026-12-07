import ARKit
import AVFoundation
import Combine
import SwiftUI

/// A head pose in rig metres: Y up, room floor centre at the origin, camera
/// looking down -Z with +Y up, as the Studio preview camera does.
struct HeadPose {
    let position: SIMD3<Float>
    let orientation: simd_quatf
}

/// How the phone sits on the head, rear camera facing forward. The display
/// orientation turns ARKit's sensor-oriented camera into an upright head.
enum HeadMount: String, CaseIterable, Identifiable {
    case landscape, landscapeFlipped, portrait
    var id: String { rawValue }
    var label: String {
        switch self {
        case .landscape: return "Landscape"
        case .landscapeFlipped: return "Landscape, flipped"
        case .portrait: return "Portrait"
        }
    }
    var orientation: UIInterfaceOrientation {
        switch self {
        case .landscape: return .landscapeRight
        case .landscapeFlipped: return .landscapeLeft
        case .portrait: return .portrait
        }
    }
}

/// IO boundary for the glasses walkthrough (#1256). ARKit fuses the phone's
/// gyro, accelerometer and camera into a 6DoF pose; this aligns it to the rig
/// with the rig scanner's two floor points. It sends no lighting output.
final class HeadPoseTracker: NSObject, ObservableObject, ARSessionDelegate {
    let session = ARSession()
    @Published private(set) var status = "Start tracking, then aim the cross at the rig origin on the floor"
    @Published private(set) var running = false
    @Published private(set) var aligned = false
    @Published private(set) var poseRate = 0.0
    var mount = HeadMount.landscape
    /// Latest pose, or nil when tracking stops, is lost or alignment changes.
    var onPose: ((HeadPose?) -> Void)?
    private var origin: SIMD3<Float>?
    private var heading: SIMD3<Float>?
    private var worldToRig: simd_float4x4?
    private var permissionGeneration = UUID()
    private var rateWindow: (start: TimeInterval, count: Int) = (0, 0)
    private var limited = false

    override init() {
        super.init()
        session.delegate = self; session.delegateQueue = .main
    }

    func start() {
        let token = permissionGeneration
        guard ARWorldTrackingConfiguration.isSupported else { status = "This device cannot run ARKit world tracking"; return }
        switch AVCaptureDevice.authorizationStatus(for: .video) {
        case .authorized: run()
        case .notDetermined:
            AVCaptureDevice.requestAccess(for: .video) { [weak self] allowed in
                DispatchQueue.main.async {
                    guard self?.permissionGeneration == token else { return }
                    if allowed { self?.run() } else { self?.status = "Camera permission denied" }
                }
            }
        default: status = "Enable camera access for Tolglow in Settings"
        }
    }

    private func run() {
        guard !running else { return }
        let configuration = ARWorldTrackingConfiguration()
        configuration.worldAlignment = .gravity
        configuration.planeDetection = [.horizontal]
        if let fastest = ARWorldTrackingConfiguration.supportedVideoFormats.max(by: { $0.framesPerSecond < $1.framesPerSecond }) {
            configuration.videoFormat = fastest
        }
        invalidateAlignment()
        session.run(configuration, options: [.resetTracking, .removeExistingAnchors])
        running = true
        status = "Look around the floor, then aim the cross at the rig origin and set it"
    }

    func stop() {
        permissionGeneration = UUID()
        session.pause(); running = false
        invalidateAlignment()
        status = "Tracking stopped. A new session needs a new floor alignment."
    }

    enum Mark { case origin, heading }

    /// Aim the screen centre at a floor point: the rig origin, then a point
    /// at least half a metre along the rig's +Z (towards the audience).
    func mark(_ kind: Mark) {
        guard running, let frame = session.currentFrame, case .normal = frame.camera.trackingState else {
            status = "Wait for normal tracking before setting floor points"; return
        }
        let query = frame.raycastQuery(from: CGPoint(x: 0.5, y: 0.5), allowing: .estimatedPlane, alignment: .horizontal)
        guard let hit = session.raycast(query).first else {
            status = "No floor under the cross yet. Sweep the floor slowly and try again."; return
        }
        let point = SIMD3(hit.worldTransform.columns.3.x, hit.worldTransform.columns.3.y, hit.worldTransform.columns.3.z)
        invalidateAlignment(keepPoints: true)
        if kind == .origin { origin = point } else { heading = point }
        guard let origin, let heading else {
            status = kind == .origin ? "Origin set. Now aim at a floor point in the rig's +Z direction (towards the audience)."
                                     : "Heading set. Now aim at the rig origin."
            return
        }
        switch FloorAlignment.worldToRig(origin: origin, heading: heading) {
        case .failure(let failure): status = failure.message
        case .success(let alignment):
            worldToRig = FloorAlignment.matrix(alignment); aligned = true
            status = "Aligned. Mount the phone, rear camera forward; the glasses follow your head."
        }
    }

    func session(_ session: ARSession, didUpdate frame: ARFrame) {
        guard let worldToRig else { return }
        guard case .normal = frame.camera.trackingState else {
            // Hold the last pose on the glasses rather than drift with a degraded one.
            if !limited { limited = true; status = "Tracking limited: keep the camera on a textured, lit scene" }
            return
        }
        if limited { limited = false; status = "Aligned. The glasses follow your head." }
        // viewMatrix(for:) is world→camera for an upright display in that orientation.
        let head = worldToRig * simd_inverse(frame.camera.viewMatrix(for: mount.orientation))
        let rotation = simd_float3x3(SIMD3(head.columns.0.x, head.columns.0.y, head.columns.0.z),
                                     SIMD3(head.columns.1.x, head.columns.1.y, head.columns.1.z),
                                     SIMD3(head.columns.2.x, head.columns.2.y, head.columns.2.z))
        let pose = HeadPose(position: SIMD3(head.columns.3.x, head.columns.3.y, head.columns.3.z),
                            orientation: simd_normalize(simd_quatf(rotation)))
        guard pose.position.x.isFinite, pose.position.y.isFinite, pose.position.z.isFinite else { return }
        onPose?(pose)
        if frame.timestamp - rateWindow.start >= 1 {
            poseRate = Double(rateWindow.count) / max(frame.timestamp - rateWindow.start, 1)
            rateWindow = (frame.timestamp, 0)
        }
        rateWindow.count += 1
    }

    private func invalidateAlignment(keepPoints: Bool = false) {
        if !keepPoints { origin = nil; heading = nil }
        let wasAligned = worldToRig != nil
        worldToRig = nil; aligned = false
        if wasAligned { onPose?(nil) }
    }

    func sessionWasInterrupted(_ session: ARSession) {
        stop(); status = "Tracking interrupted. Start again and set new floor points."
    }

    func session(_ session: ARSession, didFailWithError error: Error) {
        stop(); status = "AR tracking failed: \(error.localizedDescription)"
    }
}

/// The phone screen shows the camera with a cross for aiming at floor points.
struct WalkthroughCameraView: UIViewRepresentable {
    let session: ARSession
    func makeUIView(context: Context) -> ARSCNView {
        let view = ARSCNView(); view.session = session; view.automaticallyUpdatesLighting = false
        return view
    }
    func updateUIView(_ view: ARSCNView, context: Context) {}
}
