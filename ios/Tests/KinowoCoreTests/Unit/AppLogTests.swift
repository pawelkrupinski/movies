import Foundation
import XCTest
#if canImport(OSLog)
import OSLog
#endif
@testable import KinowoCore

final class AppLogTests: XCTestCase {

    func testContentThatDoesNotDecodeIsAnErrorAndAnOutageAWarning() {
        XCTAssertEqual(AppLog.severity(of: DecodingError.valueNotFound(Int.self, .init(codingPath: [], debugDescription: ""))), .error)
        XCTAssertEqual(AppLog.severity(of: URLError(.notConnectedToInternet)), .warning)
        XCTAssertNil(AppLog.severity(of: URLError(.cancelled)))
        XCTAssertNil(AppLog.severity(of: CancellationError()))
    }

    func testAnAbsentFileIsNeitherReadNorAFailure() {
        XCTAssertNil(LoggedFiles.contents(of: URL(fileURLWithPath: "/nowhere/\(UUID().uuidString)")))
    }

    #if canImport(OSLog)
    func testAFailedWriteIsLoggedAtError() throws {
        let name = "entry-\(UUID().uuidString)"
        LoggedFiles.save(Data("x".utf8), to: URL(fileURLWithPath: "/nowhere/\(name)"))

        XCTAssertEqual(try logged(naming: name), [.error])
    }

    private func logged(naming text: String) throws -> [OSLogEntryLog.Level] {
        try OSLogStore(scope: .currentProcessIdentifier).getEntries()
            .compactMap { $0 as? OSLogEntryLog }
            .filter { $0.subsystem == "dev.kinowo.Kinowo" && $0.composedMessage.contains(text) }
            .map(\.level)
    }
    #endif
}
