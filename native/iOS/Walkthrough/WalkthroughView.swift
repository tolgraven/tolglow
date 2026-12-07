import SwiftUI

struct WalkthroughTarget: Identifiable {
    let id = UUID()
    let origin: URL
    init(origin: URL) { self.origin = origin }
}

/// Phone-side controls for the glasses walkthrough (#1256). Align on the floor
/// with the cross, then mount the phone on the head, rear camera forward.
struct WalkthroughView: View {
    let origin: URL
    @ObservedObject private var controller = WalkthroughController.shared
    @ObservedObject private var tracker = WalkthroughController.shared.tracker
    @Environment(\.dismiss) private var dismiss

    var body: some View {
        NavigationStack {
            VStack(spacing: 0) {
                ZStack {
                    WalkthroughCameraView(session: tracker.session)
                    Image(systemName: "plus").font(.system(size: 44, weight: .thin)).foregroundStyle(.white)
                        .shadow(radius: 2).accessibilityLabel("Aiming cross")
                }
                .frame(maxHeight: .infinity)
                Form {
                    Section("Glasses") {
                        Text(controller.displayStatus)
                        if !controller.modes.isEmpty {
                            LabeledContent("Offered modes", value: controller.modes.joined(separator: ", ")).font(.caption)
                        }
                    }
                    Section("Floor alignment") {
                        Text(tracker.status)
                        HStack {
                            Button("Set origin") { tracker.mark(.origin) }
                            Spacer()
                            Button("Set +Z heading") { tracker.mark(.heading) }
                        }.buttonStyle(.bordered).disabled(!tracker.running)
                        if tracker.aligned {
                            LabeledContent("Pose rate", value: String(format: "%.0f Hz", tracker.poseRate))
                        }
                    }
                    Section("Fit") {
                        Picker("Phone mount", selection: $controller.mount) {
                            ForEach(HeadMount.allCases) { Text($0.label).tag($0) }
                        }
                        Stepper(value: $controller.diagonalFOV, in: 20...120, step: 1) {
                            LabeledContent("Diagonal field of view", value: String(format: "%.0f°", controller.diagonalFOV))
                        }
                    }
                }
                .frame(maxHeight: .infinity)
            }
            .navigationTitle("Glasses walkthrough")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) { Button("Done") { controller.stop(); dismiss() } }
            }
        }
        .onAppear { controller.start(origin: origin) }
        .onDisappear { controller.stop() }
    }
}
