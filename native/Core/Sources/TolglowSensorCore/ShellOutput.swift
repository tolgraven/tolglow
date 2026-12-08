import Foundation

/// One page of a Studio shell session's output, as `GET /api/terminal?session-id=…&cursor=…`
/// returns it (`tolglow.development.shell/read-output`): at most 64 KiB from an
/// absolute byte cursor. The JVM owns the PTY; a native terminal pane is one more
/// reader of the same session (#1335).
public struct ShellOutputPage: Decodable, Equatable, Sendable {
    public let sessionId: String
    public let state: String
    public let data: Data
    public let cursor: Int
    public let availableCursor: Int
    public let dropped: Bool
    public let rows: Int?
    public let cols: Int?

    enum CodingKeys: String, CodingKey {
        case sessionId = "session-id", state, data, cursor, rows, cols
        case availableCursor = "available-cursor", dropped = "dropped?"
    }

    public init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        sessionId = try c.decode(String.self, forKey: .sessionId)
        state = try c.decode(String.self, forKey: .state)
        data = try c.decodeIfPresent(Data.self, forKey: .data) ?? Data()
        cursor = try c.decode(Int.self, forKey: .cursor)
        availableCursor = try c.decode(Int.self, forKey: .availableCursor)
        dropped = try c.decodeIfPresent(Bool.self, forKey: .dropped) ?? false
        rows = try c.decodeIfPresent(Int.self, forKey: .rows)
        cols = try c.decodeIfPresent(Int.self, forKey: .cols)
    }

    public var running: Bool { state == "running" || state == "starting" }
}

/// Bytes for the terminal surface from one accepted page.
public struct ShellOutputDelivery: Equatable, Sendable {
    /// Output to feed the emulator.
    public let bytes: Data
    /// True for history that predates this reader: replay it without answering
    /// terminal queries in it again (the shell asked them of an earlier view).
    public let replay: Bool
    /// The JVM's ring buffer overwrote history this reader never saw.
    public let dropped: Bool
    /// More output is already waiting; read again without pausing.
    public let more: Bool
}

/// A reader's position in a session's byte history. Pure: the caller owns the
/// HTTP requests and the timing between them.
public struct ShellOutputCursor: Equatable, Sendable {
    public let sessionId: String
    public private(set) var cursor = 0
    public private(set) var caughtUp = false

    public init(sessionId: String) { self.sessionId = sessionId }

    /// Accept a page read from `cursor`. Nil for a page from another session or
    /// one that would move the cursor backwards (a stale response).
    public mutating func accept(_ page: ShellOutputPage) -> ShellOutputDelivery? {
        guard page.sessionId == sessionId, page.cursor >= cursor, page.availableCursor >= page.cursor else { return nil }
        let replay = !caughtUp
        cursor = page.cursor
        if cursor >= page.availableCursor { caughtUp = true }
        return ShellOutputDelivery(bytes: page.data, replay: replay, dropped: page.dropped, more: cursor < page.availableCursor)
    }
}

/// Splits terminal input into the bounded chunks `POST /api/terminal/input` accepts,
/// in order. The server takes up to 64 KiB per request; smaller chunks keep a large
/// paste from delaying the keystrokes typed after it.
public enum ShellInput {
    public static let chunkBytes = 4096

    public static func chunks(_ data: Data, size: Int = chunkBytes) -> [Data] {
        guard size > 0, !data.isEmpty else { return [] }
        return stride(from: 0, to: data.count, by: size).map { start in
            data.subdata(in: data.index(data.startIndex, offsetBy: start)..<data.index(data.startIndex, offsetBy: min(start + size, data.count)))
        }
    }
}
