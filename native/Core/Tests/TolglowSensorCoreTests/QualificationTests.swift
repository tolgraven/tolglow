import XCTest
@testable import TolglowSensorCore

final class QualificationTests: XCTestCase {
    func observation(_ id: Int64, at time: Double, session: String = "phone-session-1",
                     gestures: [String] = []) throws -> Observation {
        try Observation(deviceID: "d", sessionID: session, sampleID: id, timeMS: time, values: [:],
                        gestures: gestures.enumerated().map { Gesture(id: "\(id)-\($0.offset)", type: $0.element) })
    }

    func testMarksMatchGesturesAndLeftoversCountAsUnmarked() throws {
        var recorder = QualificationRecorder()
        recorder.mark("shake", atMS: 1000)
        try recorder.record(observation(1, at: 50, gestures: ["shake"]), source: "iphone", receivedMS: 1300)
        recorder.mark("shake", atMS: 5000)                 // missed: nothing arrives
        recorder.mark("twist-positive", atMS: 7000)
        try recorder.record(observation(2, at: 100, gestures: ["twist-positive"]), source: "iphone", receivedMS: 7450)
        try recorder.record(observation(3, at: 150, gestures: ["shake"]), source: "iphone", receivedMS: 9000) // unmarked
        try recorder.record(observation(4, at: 200, gestures: ["shake"]), source: "iphone", receivedMS: 900)  // before mark
        let report = recorder.report(matchWindowMS: 1000, metadata: ["build": "test"])
        XCTAssertEqual(report.marks["shake"]?.marks, 2)
        XCTAssertEqual(report.marks["shake"]?.detected, 1)
        XCTAssertEqual(report.marks["shake"]?.detectionDelayMS?.p50, 300)
        XCTAssertEqual(report.marks["twist-positive"]?.detected, 1)
        XCTAssertEqual(report.marks["twist-positive"]?.detectionDelayMS?.max, 450)
        XCTAssertEqual(report.gestureCounts, ["shake": 3, "twist-positive": 1])
        XCTAssertEqual(report.unmarkedGestures, ["shake": 2])
        XCTAssertEqual(report.metadata["build"], "test")
        XCTAssertEqual(report.durationMS, 9000 - 900)
    }

    func testSourceStatsSeparateDropsReorderDuplicatesAndClockOffset() throws {
        var recorder = QualificationRecorder()
        // Watch clock is 1,000,000 ms behind the phone; transit 40 ms, one late sample at 140 ms.
        for (id, transit) in [(0, 40.0), (1, 40), (2, 140), (4, 40), (3, 40), (4, 40)] {
            let acquired = Double(id) * 50
            try recorder.record(observation(Int64(id), at: acquired, session: "watch-session"), source: "watch",
                                receivedMS: 1_000_000 + acquired + transit + Double(recorder.samples.count) * 0.001)
        }
        let watch = try XCTUnwrap(recorder.report().sources.first)
        XCTAssertEqual(watch.source, "watch watch-se")
        XCTAssertEqual(watch.duplicates, 1)
        XCTAssertEqual(watch.reordered, 1)
        XCTAssertEqual(watch.missingSampleIDs, 0, "the late sample filled the gap")
        XCTAssertEqual(watch.acquisitionIntervalMS.count, 4)
        XCTAssertEqual(watch.acquisitionIntervalMS.p50, 50)
        XCTAssertEqual(try XCTUnwrap(watch.relativeTransitMS.max), 100, accuracy: 0.01)
        XCTAssertEqual(try XCTUnwrap(watch.relativeTransitMS.p50), 0, accuracy: 0.01)
    }

    func testArmSessionsAreSeparateSourcesAndGapsAreCounted() throws {
        var recorder = QualificationRecorder()
        for id in [0, 1, 5] { try recorder.record(observation(Int64(id), at: Double(id) * 50, session: "aaaaaaaa-1"), source: "iphone", receivedMS: Double(id) * 50) }
        for id in [0, 1] { try recorder.record(observation(Int64(id), at: Double(id) * 50, session: "bbbbbbbb-2"), source: "iphone", receivedMS: 1000 + Double(id) * 50) }
        let sources = recorder.report().sources
        XCTAssertEqual(sources.map(\.source), ["iphone aaaaaaaa", "iphone bbbbbbbb"])
        XCTAssertEqual(sources.map(\.missingSampleIDs), [3, 0])
    }

    func testCapacityIsBoundedAndReportedAndJSONIsStable() throws {
        var recorder = QualificationRecorder(capacity: 3)
        recorder.note("armed", atMS: 0)
        recorder.mark("shake", atMS: 1)
        try recorder.record(observation(0, at: 0, gestures: ["shake", "twist-positive"]), source: "iphone", receivedMS: 2)
        try recorder.record(observation(1, at: 50), source: "iphone", receivedMS: 3)
        recorder.mark("shake", atMS: .nan)
        let report = recorder.report()
        XCTAssertTrue(report.truncated)
        XCTAssertEqual(report.droppedEntries, 4, "two gestures past capacity, a sample and an invalid mark")
        XCTAssertEqual(recorder.samples.count, 1)
        let decoded = try JSONDecoder().decode(QualificationReport.self, from: report.json())
        XCTAssertEqual(decoded, report)
        XCTAssertEqual(QualificationReport.Distribution([]).p50, nil)
        XCTAssertEqual(QualificationReport.Distribution([3, 1, 2, .nan]).p50, 2)
    }
}
