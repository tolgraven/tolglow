import SwiftUI
import TolglowSensorCore

/// Owns one optional qualification recording on the iPhone. Observations are
/// appended off the SwiftUI publish path; the visible summary refreshes at most
/// twice a second so a 40 Hz stream does not redraw the whole app.
@MainActor final class QualificationSession: ObservableObject {
    @Published private(set) var recording = false
    @Published private(set) var summary = "Not recording"
    @Published private(set) var exported: URL?
    private var recorder = QualificationRecorder()
    private var lastRefresh = 0.0

    static var nowMS: Double { ProcessInfo.processInfo.systemUptime * 1000 }

    func start() {
        recorder = QualificationRecorder(); exported = nil; recording = true
        recorder.note("recording started", atMS: Self.nowMS)
        refresh(force: true)
    }

    func stop() {
        guard recording else { return }
        recorder.note("recording stopped", atMS: Self.nowMS)
        recording = false
        refresh(force: true)
    }

    func record(_ observation: Observation, source: String) {
        guard recording else { return }
        recorder.record(observation, source: source, receivedMS: Self.nowMS)
        refresh(force: !observation.gestures.isEmpty)
    }

    func mark(_ kind: String) {
        guard recording else { return }
        recorder.mark(kind, atMS: Self.nowMS)
        refresh(force: true)
    }

    func note(_ text: String) {
        guard recording else { return }
        recorder.note(text, atMS: Self.nowMS)
    }

    /// Writes the report to a temporary file for the share sheet. Contains
    /// device/session ID prefixes and timings only, never pairing tokens.
    func export(metadata: [String: String]) {
        let report = recorder.report(metadata: metadata)
        do {
            let url = FileManager.default.temporaryDirectory
                .appendingPathComponent("tolglow-qualification-\(Int(Date().timeIntervalSince1970)).json")
            try report.json().write(to: url, options: .atomic)
            exported = url
        } catch { summary = "Report could not be written" }
    }

    private func refresh(force: Bool) {
        let now = Self.nowMS
        guard force || now - lastRefresh >= 500 else { return }
        lastRefresh = now
        let marks = recorder.marks.count, gestures = recorder.gestures.count
        summary = "\(recorder.samples.count) samples · \(gestures) gestures · \(marks) marks"
            + (recorder.isFull ? " · FULL" : "")
    }
}

struct QualificationView: View {
    @ObservedObject var session: QualificationSession
    let metadata: @MainActor () -> [String: String]
    private let kinds = [("primary-action", "Primary"), ("shake", "Shake"),
                         ("twist-positive", "Twist +"), ("twist-negative", "Twist −")]
    var body: some View {
        Section {
            Text(session.summary).font(.caption.monospacedDigit())
            Button(session.recording ? "Stop recording" : "Start recording") {
                if session.recording { session.stop() } else { session.start() }
            }.accessibilityIdentifier("qualification-record")
            if session.recording {
                Text("Tap a mark just before you perform the gesture.").font(.caption2).foregroundStyle(.secondary)
                LazyVGrid(columns: [GridItem(.adaptive(minimum: 80))], spacing: 8) {
                    ForEach(kinds, id: \.0) { kind, label in
                        Button(label) { session.mark(kind) }.buttonStyle(.bordered)
                            .accessibilityIdentifier("qualification-mark-\(kind)")
                    }
                }
            } else {
                Button("Prepare report") { session.export(metadata: metadata()) }
                if let url = session.exported {
                    ShareLink("Share report", item: url)
                }
            }
        } header: {
            Text("Qualification recording")
        } footer: {
            Text("Records what this iPhone sends for itself and the paired Watch, plus your marks. Transit is relative to the fastest sample, not absolute latency. Attach the report to the matching GitHub issue.")
        }
    }
}
