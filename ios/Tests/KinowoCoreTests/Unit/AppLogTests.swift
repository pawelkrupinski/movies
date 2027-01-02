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
        XCTAssertNil(AppLog.contents(of: URL(fileURLWithPath: "/nowhere/\(UUID().uuidString)")))
    }

    #if canImport(OSLog)
    func testAFailedWriteIsLoggedAtError() throws {
        let name = "entry-\(UUID().uuidString)"
        AppLog.save(Data("x".utf8), to: URL(fileURLWithPath: "/nowhere/\(name)"))

        XCTAssertEqual(try logged(naming: name), [.error])
    }

    func testAnUndecodableCatalogAnswerIsLoggedAtError() throws {
        let url = try XCTUnwrap(URL(string: "https://catalog.invalid/api/cinemas"))
        let response = try XCTUnwrap(HTTPURLResponse(url: url, statusCode: 200, httpVersion: nil, headerFields: nil))
        let since = Date().addingTimeInterval(-1)

        XCTAssertNil(CinemaCatalog.reply(.success((Data("<html>".utf8), response)), sentURL: url, currentURL: url))

        XCTAssertEqual(try logged(naming: "/api/cinemas", since: since), [.error])
    }

    private func logged(naming text: String, since: Date = .distantPast) throws -> [OSLogEntryLog.Level] {
        try OSLogStore(scope: .currentProcessIdentifier).getEntries()
            .compactMap { $0 as? OSLogEntryLog }
            .filter { $0.subsystem == "dev.kinowo.Kinowo" && $0.date >= since && $0.composedMessage.contains(text) }
            .map(\.level)
    }
    #endif
}
