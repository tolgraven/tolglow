import XCTest
@testable import TolglowSensorCore

final class ShellOutputTests: XCTestCase {
    private func page(_ json: String) throws -> ShellOutputPage {
        try JSONDecoder().decode(ShellOutputPage.self, from: Data(json.utf8))
    }

    func testDecodesTheJvmReadPage() throws {
        let p = try page(#"{"session-id":"s1","state":"running","data":"aGk=","cursor":2,"available-cursor":5,"dropped?":false,"rows":24,"cols":80,"workspace-id":"w"}"#)
        XCTAssertEqual(p.sessionId, "s1")
        XCTAssertEqual(p.data, Data("hi".utf8))
        XCTAssertEqual(p.availableCursor, 5)
        XCTAssertTrue(p.running)
        XCTAssertEqual(p.cols, 80)
    }

    func testHistoryIsReplayUntilTheReaderCatchesUp() throws {
        var reader = ShellOutputCursor(sessionId: "s1")
        let first = reader.accept(try page(#"{"session-id":"s1","state":"running","data":"YQ==","cursor":1,"available-cursor":3}"#))
        XCTAssertEqual(first, ShellOutputDelivery(bytes: Data("a".utf8), replay: true, dropped: false, more: true))
        let second = reader.accept(try page(#"{"session-id":"s1","state":"running","data":"YmM=","cursor":3,"available-cursor":3}"#))
        XCTAssertEqual(second?.replay, true)
        XCTAssertEqual(second?.more, false)
        XCTAssertTrue(reader.caughtUp)
        let live = reader.accept(try page(#"{"session-id":"s1","state":"running","data":"ZA==","cursor":4,"available-cursor":4}"#))
        XCTAssertEqual(live?.replay, false)
        XCTAssertEqual(reader.cursor, 4)
    }

    func testStaleOrForeignPagesAreRefused() throws {
        var reader = ShellOutputCursor(sessionId: "s1")
        _ = reader.accept(try page(#"{"session-id":"s1","state":"running","data":"","cursor":5,"available-cursor":5}"#))
        XCTAssertNil(reader.accept(try page(#"{"session-id":"s1","state":"running","data":"","cursor":4,"available-cursor":5}"#)))
        XCTAssertNil(reader.accept(try page(#"{"session-id":"s2","state":"running","data":"","cursor":9,"available-cursor":9}"#)))
        XCTAssertEqual(reader.cursor, 5)
    }

    func testInputSplitsIntoOrderedBoundedChunks() {
        let data = Data((0..<10).map { UInt8($0) })
        XCTAssertEqual(ShellInput.chunks(data, size: 4).map { Array($0) }, [[0, 1, 2, 3], [4, 5, 6, 7], [8, 9]])
        XCTAssertEqual(ShellInput.chunks(Data()), [])
    }
}
