import XCTest
@testable import TolglowSensorCore

final class MotionGestureTests: XCTestCase {
    /// 50 Hz samples. `accel` and `rotation` give one channel triple per sample.
    func run(_ detector: inout MotionGestureDetector, from start: Double = 0,
             _ samples: [(accel: [Double], rotation: [Double])]) -> [(Double, Gesture)] {
        var out: [(Double, Gesture)] = []
        for (i, s) in samples.enumerated() {
            let t = start + Double(i) * 20
            let values = ["accel-x": s.accel[0], "accel-y": s.accel[1], "accel-z": s.accel[2],
                          "rotation-x": s.rotation[0], "rotation-y": s.rotation[1], "rotation-z": s.rotation[2]]
            out += detector.observe(timeMS: t, values: values).map { (t, $0) }
        }
        return out
    }
    let still = (accel: [0.0, 0, 0], rotation: [0.0, 0, 0])
    func shake(_ strokes: Int, peak: Double = 20, axis: Int = 1) -> [(accel: [Double], rotation: [Double])] {
        (0..<strokes).flatMap { n -> [(accel: [Double], rotation: [Double])] in
            var a = [0.0, 0, 0]; a[axis] = n.isMultiple(of: 2) ? peak : -peak
            return [(a, [0, 0, 0]), (a, [0, 0, 0]), ([0, 0, 0], [0, 0, 0])]
        }
    }
    func twist(rate: Double, samples: Int, axis: Int = 0) -> [(accel: [Double], rotation: [Double])] {
        var r = [0.0, 0, 0]; r[axis] = rate
        return Array(repeating: ([0, 0, 0], r), count: samples)
    }

    func testShakeNeedsReversalsAndFiresOnceWithStableIDs() throws {
        var detector = try MotionGestureDetector(sessionID: "s1", thresholds: .watch)
        let fired = run(&detector, [still] + shake(4) + [still])
        XCTAssertEqual(fired.map(\.1.type), ["shake"])
        XCTAssertEqual(fired[0].1.id, "s1/shake/1")
        XCTAssertEqual(fired[0].1.confidence!, 20.0 / 24, accuracy: 1e-9)
        // Same input after the refractory window yields a new, distinct ID.
        let again = run(&detector, from: 2000, [still] + shake(4))
        XCTAssertEqual(again.map(\.1.id), ["s1/shake/2"])
    }

    func testOneWayJoltWeakMotionAndAxisChangesAreNotShakes() throws {
        var detector = try MotionGestureDetector(sessionID: "s", thresholds: .watch)
        XCTAssertTrue(run(&detector, [still] + shake(1) + shake(1) + shake(1)).isEmpty, "same-direction jolts")
        XCTAssertTrue(run(&detector, from: 1000, [still] + shake(6, peak: 8)).isEmpty, "below threshold")
        let mixed = [still] + shake(2, axis: 0) + shake(2, axis: 1)
        XCTAssertTrue(run(&detector, from: 2000, mixed).isEmpty, "reversals split across axes")
    }

    func testSlowShakeOutsideTheWindowDoesNotFire() throws {
        var detector = try MotionGestureDetector(sessionID: "s", thresholds: .watch)
        var slow: [(accel: [Double], rotation: [Double])] = [still]
        for stroke in shake(4) { slow.append(stroke); slow += Array(repeating: still, count: 8) }
        XCTAssertTrue(run(&detector, slow).isEmpty)
    }

    func testTwistDirectionAxisAndRefractory() throws {
        var detector = try MotionGestureDetector(sessionID: "s", thresholds: .watch)
        // 8 rad/s for 0.12 s = 0.96 rad > 0.8 rad on the watch's x axis.
        let positive = run(&detector, [still] + twist(rate: 8, samples: 7) + [still])
        XCTAssertEqual(positive.map(\.1.type), ["twist-positive"])
        // Immediately reversing is inside the refractory window.
        XCTAssertTrue(run(&detector, from: 180, twist(rate: -8, samples: 7)).isEmpty)
        let negative = run(&detector, from: 1000, [still] + twist(rate: -8, samples: 7))
        XCTAssertEqual(negative.map(\.1.type), ["twist-negative"])
        // The phone measures twist about y, so x rotation is ignored there.
        var phone = try MotionGestureDetector(sessionID: "p", thresholds: .phone)
        XCTAssertTrue(run(&phone, [still] + twist(rate: 8, samples: 10)).isEmpty)
        XCTAssertEqual(run(&phone, from: 1000, [still] + twist(rate: 8, samples: 7, axis: 1)).map(\.1.type), ["twist-positive"])
    }

    func testWobbleAndSlowTurnsAreNotTwists() throws {
        var detector = try MotionGestureDetector(sessionID: "s", thresholds: .watch)
        let wobble = (0..<20).flatMap { n in twist(rate: n.isMultiple(of: 2) ? 9 : -9, samples: 3) }
        XCTAssertTrue(run(&detector, [still] + wobble).isEmpty)
        XCTAssertTrue(run(&detector, from: 2000, [still] + twist(rate: 4, samples: 50)).isEmpty)
    }

    func testGapsAndMissingChannelsNeverIntegrateFabricatedMotion() throws {
        var detector = try MotionGestureDetector(sessionID: "s", thresholds: .watch)
        let rate = ["rotation-x": 8.0]
        XCTAssertTrue(detector.observe(timeMS: 0, values: rate).isEmpty)
        XCTAssertTrue(detector.observe(timeMS: 60, values: rate).isEmpty) // 0.48 rad
        XCTAssertTrue(detector.observe(timeMS: 400, values: rate).isEmpty, "gap resets")
        XCTAssertTrue(detector.observe(timeMS: 460, values: rate).isEmpty) // 0.48 rad again
        XCTAssertTrue(detector.observe(timeMS: 470, values: [:]).isEmpty, "missing channel resets")
        XCTAssertTrue(detector.observe(timeMS: 530, values: rate).isEmpty)
        XCTAssertTrue(detector.observe(timeMS: 520, values: rate).isEmpty, "clock went backwards")
        XCTAssertTrue(detector.observe(timeMS: .nan, values: rate).isEmpty)
    }

    func testGesturesTravelInValidObservationsAndBadInputIsRejected() throws {
        var detector = try MotionGestureDetector(sessionID: UUID().uuidString, thresholds: .watch)
        let gestures = run(&detector, [still] + shake(4)).map(\.1)
        let observation = try Observation(deviceID: "watch", sessionID: "s", sampleID: 1, timeMS: 1,
                                          values: [:], gestures: gestures)
        let decoded = try SensorOSC.decode(SensorOSC.encode(observation))
        XCTAssertEqual(decoded.gestures, gestures)
        XCTAssertTrue(String(decoding: try observation.json(), as: UTF8.self).contains(#""confidence":"#))
        XCTAssertFalse(String(decoding: try Observation(deviceID: "w", sessionID: "s", sampleID: 1, timeMS: 1,
                       values: [:], gestures: [Gesture(id: "g")]).json(), as: UTF8.self).contains("confidence"))
        XCTAssertThrowsError(try Observation(deviceID: "w", sessionID: "s", sampleID: 1, timeMS: 1, values: [:],
                                             gestures: [Gesture(id: "g", type: "shake", confidence: 1.5)]))
        XCTAssertThrowsError(try Observation(deviceID: "w", sessionID: "s", sampleID: 1, timeMS: 1, values: [:],
                                             gestures: [Gesture(id: "g", type: "wave")]))
        XCTAssertThrowsError(try MotionGestureThresholds(twistAxis: "roll"))
        XCTAssertThrowsError(try MotionGestureThresholds(shakeReversals: 0, twistAxis: "rotation-x"))
        XCTAssertThrowsError(try MotionGestureDetector(sessionID: "", thresholds: .watch))
        let encoded = try JSONEncoder().encode(MotionGestureThresholds.phone)
        XCTAssertEqual(try JSONDecoder().decode(MotionGestureThresholds.self, from: encoded), .phone)
    }

    /// Pinned by test/tolglow/sensors/osc_test.clj, which decodes this exact text on the host.
    func testWireTextMatchesTheHostDecoderFixture() throws {
        let observation = try Observation(deviceID: "watch-a", sessionID: "s1", sampleID: 3, timeMS: 40,
            values: ["rotation-x": -8],
            gestures: [Gesture(id: "s1/shake/1", type: "shake", confidence: 20.0 / 24),
                       Gesture(id: "s1/twist-negative/2", type: "twist-negative")])
        XCTAssertEqual(String(decoding: try observation.json(), as: UTF8.self),
            #"{"device-id":"watch-a","gestures":[{"confidence":0.8333333333333334,"id":"s1/shake/1","phase":"pulse","type":"shake"},{"id":"s1/twist-negative/2","phase":"pulse","type":"twist-negative"}],"sample-id":3,"session-id":"s1","time-ms":40,"values":{"rotation-x":-8},"version":1}"#)
    }
}
