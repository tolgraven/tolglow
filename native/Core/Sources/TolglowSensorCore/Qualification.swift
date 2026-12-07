import Foundation

/// Bounded, pure log of one conductor qualification session on the iPhone.
/// The app feeds it what it actually sent (its own samples and relayed Watch
/// samples) and the operator's ground-truth marks ("I shook now"). The report
/// is evidence to attach to a GitHub issue; it is not a host acceptance check.
///
/// Clocks: `receivedMS` is the iPhone's monotonic uptime in milliseconds;
/// `deviceTimeMS` is the source's own acquisition clock. Because those clocks
/// have an unknown constant offset, transit is reported as *relative* delay:
/// each sample's (received − acquired) minus the smallest seen for that source.
/// That measures queueing and jitter, never absolute latency.
public struct QualificationRecorder: Sendable {
    public struct Sample: Codable, Equatable, Sendable {
        public let source: String
        public let sampleID: Int64
        public let deviceTimeMS: Double
        public let receivedMS: Double
        public let gestures: [String]
    }
    public struct Mark: Codable, Equatable, Sendable {
        public let kind: String
        public let atMS: Double
    }
    public struct Note: Codable, Equatable, Sendable {
        public let text: String
        public let atMS: Double
    }

    public let capacity: Int
    public private(set) var samples: [Sample] = []
    public private(set) var marks: [Mark] = []
    public private(set) var notes: [Note] = []
    /// Gesture pulses seen by type, with the receipt time of each.
    public private(set) var gestures: [(type: String, atMS: Double)] = []
    public private(set) var dropped = 0

    public init(capacity: Int = 50_000) {
        self.capacity = max(1, capacity)
    }

    public var isFull: Bool { samples.count + marks.count + notes.count + gestures.count >= capacity }

    public mutating func record(_ observation: Observation, source: String, receivedMS: Double) {
        guard receivedMS.isFinite, !isFull else { dropped += 1; return }
        let types = observation.gestures.map(\.type)
        // Each arm restarts sample IDs, so one source per arm session.
        samples.append(Sample(source: "\(source) \(observation.sessionID.prefix(8))", sampleID: observation.sampleID,
                              deviceTimeMS: observation.timeMS, receivedMS: receivedMS, gestures: types))
        for type in types { if isFull { dropped += 1 } else { gestures.append((type, receivedMS)) } }
    }

    public mutating func mark(_ kind: String, atMS: Double) {
        guard atMS.isFinite, !kind.isEmpty, !isFull else { dropped += 1; return }
        marks.append(Mark(kind: kind, atMS: atMS))
    }

    public mutating func note(_ text: String, atMS: Double) {
        guard atMS.isFinite, !isFull else { dropped += 1; return }
        notes.append(Note(text: String(text.prefix(200)), atMS: atMS))
    }

    /// Matches each mark to the first unmatched gesture of the same type that
    /// arrives within `matchWindowMS` after it. Gestures left over are false
    /// positives (or performed without a mark).
    public func report(matchWindowMS: Double = 1000, metadata: [String: String] = [:]) -> QualificationReport {
        var bySource: [String: [Sample]] = [:]
        for sample in samples { bySource[sample.source, default: []].append(sample) }
        let sources = bySource.keys.sorted().map { key in Self.stats(key, bySource[key]!) }

        var used = Set<Int>()
        var kinds: [String: QualificationReport.MarkStats] = [:]
        var delays: [String: [Double]] = [:]
        for mark in marks.sorted(by: { $0.atMS < $1.atMS }) {
            var stats = kinds[mark.kind] ?? .init(marks: 0, detected: 0, detectionDelayMS: nil)
            stats.marks += 1
            if let hit = gestures.indices.first(where: { !used.contains($0) && gestures[$0].type == mark.kind
                && gestures[$0].atMS >= mark.atMS && gestures[$0].atMS - mark.atMS <= matchWindowMS }) {
                used.insert(hit); stats.detected += 1
                delays[mark.kind, default: []].append(gestures[hit].atMS - mark.atMS)
            }
            kinds[mark.kind] = stats
        }
        for key in kinds.keys { kinds[key]!.detectionDelayMS = QualificationReport.Distribution(delays[key] ?? []) }
        var unmatched: [String: Int] = [:]
        var counts: [String: Int] = [:]
        for (i, g) in gestures.enumerated() {
            counts[g.type, default: 0] += 1
            if !used.contains(i) { unmatched[g.type, default: 0] += 1 }
        }
        let span = (samples.map(\.receivedMS) + marks.map(\.atMS) + notes.map(\.atMS))
        return QualificationReport(
            version: 1, metadata: metadata,
            durationMS: span.isEmpty ? 0 : span.max()! - span.min()!,
            matchWindowMS: matchWindowMS, sources: sources, gestureCounts: counts,
            marks: kinds, unmarkedGestures: unmatched,
            notes: notes, droppedEntries: dropped, truncated: isFull)
    }

    static func stats(_ source: String, _ list: [Sample]) -> QualificationReport.SourceStats {
        let ordered = list.sorted { $0.receivedMS < $1.receivedMS }
        var intervals: [Double] = [], missing = 0, reordered = 0, duplicates = 0
        var seen = Set<Int64>(), highest: Int64?, timeByID: [Int64: Double] = [:]
        for s in ordered {
            if !seen.insert(s.sampleID).inserted { duplicates += 1; continue }
            if let h = highest {
                if s.sampleID < h { reordered += 1; missing = max(0, missing - 1) }
                else { missing += Int(s.sampleID - h - 1) }
            }
            highest = max(highest ?? s.sampleID, s.sampleID)
            timeByID[s.sampleID] = s.deviceTimeMS
        }
        // Acquisition cadence between consecutive sample IDs only, so a drop
        // shows up in missingSampleIDs rather than as one long interval.
        for (id, time) in timeByID { if let previous = timeByID[id - 1] { intervals.append(time - previous) } }
        let offsets = ordered.map { $0.receivedMS - $0.deviceTimeMS }
        let floor = offsets.min() ?? 0
        return .init(source: source, samples: ordered.count, missingSampleIDs: missing,
                     reordered: reordered, duplicates: duplicates,
                     acquisitionIntervalMS: .init(intervals),
                     relativeTransitMS: .init(offsets.map { $0 - floor }))
    }
}

public struct QualificationReport: Codable, Equatable, Sendable {
    public struct Distribution: Codable, Equatable, Sendable {
        public let count: Int
        public let p50: Double?
        public let p95: Double?
        public let max: Double?
        public init(_ values: [Double]) {
            let sorted = values.filter(\.isFinite).sorted()
            count = sorted.count
            func q(_ p: Double) -> Double? {
                sorted.isEmpty ? nil : sorted[Swift.min(sorted.count - 1, Int((Double(sorted.count - 1) * p).rounded()))]
            }
            p50 = q(0.5); p95 = q(0.95); max = sorted.last
        }
    }
    public struct SourceStats: Codable, Equatable, Sendable {
        public let source: String
        public let samples: Int
        public let missingSampleIDs: Int
        public let reordered: Int
        public let duplicates: Int
        public let acquisitionIntervalMS: Distribution
        public let relativeTransitMS: Distribution
    }
    public struct MarkStats: Codable, Equatable, Sendable {
        public var marks: Int
        public var detected: Int
        public var detectionDelayMS: Distribution?
    }
    public let version: Int
    public let metadata: [String: String]
    public let durationMS: Double
    public let matchWindowMS: Double
    public let sources: [SourceStats]
    public let gestureCounts: [String: Int]
    public let marks: [String: MarkStats]
    public let unmarkedGestures: [String: Int]
    public let notes: [QualificationRecorder.Note]
    public let droppedEntries: Int
    public let truncated: Bool

    public func json() throws -> Data {
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.sortedKeys, .prettyPrinted, .withoutEscapingSlashes]
        return try encoder.encode(self)
    }
}
