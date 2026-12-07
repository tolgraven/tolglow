import Foundation

/// Tunable thresholds for the semantic motion gestures a conductor device can
/// emit. Values are SI: acceleration in m/s² (gravity removed), rotation rate in
/// rad/s, angles in radians and times in milliseconds of the device's monotonic
/// acquisition clock. These are starting points; real mounting and wrist
/// calibration is a hardware gate, not something a synthetic test settles.
public struct MotionGestureThresholds: Codable, Equatable, Sendable {
    /// Peak user acceleration a single shake stroke must reach.
    public let shakeAcceleration: Double
    /// Direction reversals of the dominant axis needed to call it a shake.
    public let shakeReversals: Int
    /// All strokes of one shake must fall within this window.
    public let shakeWindowMS: Double
    /// Rotation-rate input channel that a twist is measured about.
    public let twistAxis: String
    /// Rotation rate that starts (and, at half, sustains) a twist.
    public let twistRate: Double
    /// Angle the device must turn, in one direction, while twisting.
    public let twistAngle: Double
    /// No further gesture of the same kind for this long after one fires.
    public let refractoryMS: Double
    /// A larger sample gap resets partial gestures instead of integrating across it.
    public let maximumGapMS: Double

    public static let twistAxes: Set<String> = ["rotation-x", "rotation-y", "rotation-z"]

    public init(shakeAcceleration: Double = 12, shakeReversals: Int = 3, shakeWindowMS: Double = 700,
                twistAxis: String, twistRate: Double = 6, twistAngle: Double = 0.8,
                refractoryMS: Double = 450, maximumGapMS: Double = 200) throws {
        guard [shakeAcceleration, shakeWindowMS, twistRate, twistAngle, refractoryMS, maximumGapMS].allSatisfy({ $0.isFinite && $0 > 0 }),
              (1...16).contains(shakeReversals), Self.twistAxes.contains(twistAxis)
        else { throw SensorError.invalid("Motion gesture thresholds") }
        self.shakeAcceleration = shakeAcceleration; self.shakeReversals = shakeReversals
        self.shakeWindowMS = shakeWindowMS; self.twistAxis = twistAxis; self.twistRate = twistRate
        self.twistAngle = twistAngle; self.refractoryMS = refractoryMS; self.maximumGapMS = maximumGapMS
    }

    public init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        try self.init(shakeAcceleration: c.decode(Double.self, forKey: .shakeAcceleration),
                      shakeReversals: c.decode(Int.self, forKey: .shakeReversals),
                      shakeWindowMS: c.decode(Double.self, forKey: .shakeWindowMS),
                      twistAxis: c.decode(String.self, forKey: .twistAxis),
                      twistRate: c.decode(Double.self, forKey: .twistRate),
                      twistAngle: c.decode(Double.self, forKey: .twistAngle),
                      refractoryMS: c.decode(Double.self, forKey: .refractoryMS),
                      maximumGapMS: c.decode(Double.self, forKey: .maximumGapMS))
    }

    /// Watch: forearm roll is about the watch's x axis (along the arm).
    public static let watch = try! MotionGestureThresholds(twistAxis: "rotation-x")
    /// Phone held upright: a twist turns it about its long y axis.
    public static let phone = try! MotionGestureThresholds(twistAxis: "rotation-y")
}

/// Recognises `shake`, `twist-positive` and `twist-negative` pulses from processed
/// device motion. Pure and deterministic: no clock, timer or RNG; the caller
/// supplies acquisition time. One detector belongs to one armed session, so its
/// gesture IDs (`<session>/<kind>/<n>`) are unique within that session.
/// Twist sign follows the right-hand rule about the configured axis.
public struct MotionGestureDetector: Sendable {
    public static let types: Set<String> = ["shake", "twist-positive", "twist-negative"]

    public let thresholds: MotionGestureThresholds
    private let sessionID: String
    private var count = 0
    private var lastTimeMS: Double?
    // Shake: dominant axis/sign of the last stroke, reversal count, window start, peak.
    private var stroke: (axis: Int, positive: Bool)?
    private var reversals = 0
    private var shakeStartMS = 0.0
    private var shakePeak = 0.0
    private var shakeQuietUntilMS = -Double.infinity
    // Twist: integrated angle in the current direction.
    private var twistAngle = 0.0
    private var twistPeak = 0.0
    private var twistQuietUntilMS = -Double.infinity

    public init(sessionID: String, thresholds: MotionGestureThresholds) throws {
        guard !sessionID.isEmpty, sessionID.utf8.count <= 96 else { throw SensorError.invalid("Gesture session") }
        self.sessionID = sessionID; self.thresholds = thresholds
    }

    /// Feeds one sample of `accel-x/y/z` (m/s²) and `rotation-x/y/z` (rad/s).
    /// Missing channels never fabricate motion; a non-advancing clock or a gap
    /// longer than `maximumGapMS` drops partial gestures and restarts from here.
    public mutating func observe(timeMS: Double, values: [String: Double]) -> [Gesture] {
        guard timeMS.isFinite else { resetPartial(); lastTimeMS = nil; return [] }
        defer { lastTimeMS = timeMS }
        guard let last = lastTimeMS, timeMS > last, timeMS - last <= thresholds.maximumGapMS else {
            resetPartial(); return []
        }
        let dt = (timeMS - last) / 1000
        var result: [Gesture] = []
        if let shake = observeShake(timeMS: timeMS, values: values) { result.append(shake) }
        if let twist = observeTwist(timeMS: timeMS, dt: dt, values: values) { result.append(twist) }
        return result
    }

    private mutating func resetPartial() {
        stroke = nil; reversals = 0; shakePeak = 0; twistAngle = 0; twistPeak = 0
    }

    private mutating func gesture(_ type: String, confidence: Double) -> Gesture {
        count += 1
        return Gesture(id: "\(sessionID)/\(type)/\(count)", type: type,
                       confidence: max(0, min(1, confidence)))
    }

    private mutating func observeShake(timeMS: Double, values: [String: Double]) -> Gesture? {
        guard let x = values["accel-x"], let y = values["accel-y"], let z = values["accel-z"],
              x.isFinite, y.isFinite, z.isFinite else { stroke = nil; reversals = 0; shakePeak = 0; return nil }
        if timeMS < shakeQuietUntilMS { return nil }
        if stroke != nil, timeMS - shakeStartMS > thresholds.shakeWindowMS {
            stroke = nil; reversals = 0; shakePeak = 0
        }
        let axes = [x, y, z]
        let magnitude = sqrt(x*x + y*y + z*z)
        guard magnitude >= thresholds.shakeAcceleration else { return nil }
        let axis = axes.indices.max(by: { abs(axes[$0]) < abs(axes[$1]) })!
        let positive = axes[axis] > 0
        switch stroke {
        case nil:
            stroke = (axis, positive); reversals = 0; shakeStartMS = timeMS; shakePeak = magnitude
        case let (previousAxis, previousPositive)? where previousAxis == axis && previousPositive != positive:
            stroke = (axis, positive); reversals += 1; shakePeak = max(shakePeak, magnitude)
        case let (previousAxis, _)? where previousAxis != axis:
            // A stroke on another axis is a new motion, not a reversal.
            stroke = (axis, positive); reversals = 0; shakeStartMS = timeMS; shakePeak = magnitude
        default:
            shakePeak = max(shakePeak, magnitude)
        }
        guard reversals >= thresholds.shakeReversals else { return nil }
        let confidence = shakePeak / (2 * thresholds.shakeAcceleration)
        stroke = nil; reversals = 0; shakePeak = 0
        shakeQuietUntilMS = timeMS + thresholds.refractoryMS
        return gesture("shake", confidence: confidence)
    }

    private mutating func observeTwist(timeMS: Double, dt: Double, values: [String: Double]) -> Gesture? {
        guard let rate = values[thresholds.twistAxis], rate.isFinite else { twistAngle = 0; twistPeak = 0; return nil }
        if timeMS < twistQuietUntilMS { twistAngle = 0; twistPeak = 0; return nil }
        let started = twistAngle != 0
        let sustained = abs(rate) >= (started ? thresholds.twistRate / 2 : thresholds.twistRate)
        guard sustained, !started || (rate > 0) == (twistAngle > 0) else { twistAngle = 0; twistPeak = 0; return nil }
        twistAngle += rate * dt
        twistPeak = max(twistPeak, abs(rate))
        guard abs(twistAngle) >= thresholds.twistAngle else { return nil }
        let type = twistAngle > 0 ? "twist-positive" : "twist-negative"
        let confidence = twistPeak / (2 * thresholds.twistRate)
        twistAngle = 0; twistPeak = 0
        twistQuietUntilMS = timeMS + thresholds.refractoryMS
        return gesture(type, confidence: confidence)
    }
}
