import XCTest
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoAuth

/// `HttpHiddenFilmsClient`'s writes tell an edit the server refuses for good
/// from a failure worth resending, so `StateSyncService` can stop owing the
/// one and keep the other queued. Mirrors Android `HttpHiddenFilmsClientTest`.
final class HttpHiddenFilmsClientTests: XCTestCase {

    /// Only 400 (over-long title, unknown country) and 413 (full bucket) are
    /// refused for good; a 403 in particular is as likely a Cloudflare
    /// challenge in front of the app. Every status is a row of the repo's
    /// retry-classification table, which the web and Android hold their own
    /// rule to as well — for a hide, an unhide and a clear alike.
    func testEveryWriteSettlesEveryStatusAsTheRetryClassificationTableSays() async throws {
        try await assertEveryCallSettlesAsTheTableSays(
            source: "user-state:hidden-films-write",
            isPermanent: HiddenFilmsWriteRefused.isPermanent,
            refusedStatus: { ($0 as? HiddenFilmsWriteRefused)?.statusCode },
            calls: [
                ("hide", { _ = try await HttpHiddenFilmsClient(session: $0).hide(country: "pl", title: "Film") }),
                ("unhide", { _ = try await HttpHiddenFilmsClient(session: $0).unhide(country: "pl", title: "Film") }),
                ("clear", { _ = try await HttpHiddenFilmsClient(session: $0).clear(country: "pl") }),
            ])
    }

    // MARK: - The pure halves: the request a fetch sends, what each answer means

    private let state = Data(#"{"hiddenFilms":["A","B"]}"#.utf8)
    private let validators = ["ETag": "\"e1\"", "Last-Modified": "Mon, 01 Jan 2026 00:00:00 GMT"]

    func testAFetchSendsBothValidatorsItHolds() {
        let both = HttpHiddenFilmsClient.fetchRequest(country: "pl", etag: "\"e1\"", lastModified: "lm")
        XCTAssertEqual(both.value(forHTTPHeaderField: "If-None-Match"), "\"e1\"")
        XCTAssertEqual(both.value(forHTTPHeaderField: "If-Modified-Since"), "lm")
        XCTAssertEqual(both.value(forHTTPHeaderField: "User-Agent"), KinowoUserAgent.value)
        let onlyDate = HttpHiddenFilmsClient.fetchRequest(country: "pl", etag: nil, lastModified: "lm")
        XCTAssertNil(onlyDate.value(forHTTPHeaderField: "If-None-Match"))
        XCTAssertEqual(onlyDate.value(forHTTPHeaderField: "If-Modified-Since"), "lm")
        let neither = HttpHiddenFilmsClient.fetchRequest(country: "pl", etag: nil, lastModified: nil)
        XCTAssertNil(neither.value(forHTTPHeaderField: "If-None-Match"))
        XCTAssertNil(neither.value(forHTTPHeaderField: "If-Modified-Since"))
    }

    func testAFetchAnswerIsUnchangedCurrentOrAThrow() throws {
        XCTAssertEqual(try HttpHiddenFilmsClient.fetchOutcome(data: Data(), response: httpAnswer(304)), .notModified)
        XCTAssertEqual(try HttpHiddenFilmsClient.fetchOutcome(data: state, response: httpAnswer(200, headers: validators)),
                       .current(HiddenFilmsResult(hiddenFilms: ["A", "B"], etag: "\"e1\"", lastModified: "Mon, 01 Jan 2026 00:00:00 GMT")))
        XCTAssertThrowsError(try HttpHiddenFilmsClient.fetchOutcome(data: state, response: httpAnswer(500)))
        XCTAssertThrowsError(try HttpHiddenFilmsClient.fetchOutcome(data: state, response: httpAnswer(200)), "a 200 without validators is malformed")
        XCTAssertThrowsError(try HttpHiddenFilmsClient.fetchOutcome(data: state, response: URLResponse()), "not an HTTP answer")
    }

    func testAWriteAnswerIsTheStateARefusalOrARetryableFailure() throws {
        XCTAssertEqual(try HttpHiddenFilmsClient.writeOutcome(data: state, response: httpAnswer(200, headers: validators)).hiddenFilms, ["A", "B"])
        XCTAssertThrowsError(try HttpHiddenFilmsClient.writeOutcome(data: state, response: httpAnswer(413))) {
            XCTAssertEqual($0 as? HiddenFilmsWriteRefused, HiddenFilmsWriteRefused(statusCode: 413))
        }
        XCTAssertThrowsError(try HttpHiddenFilmsClient.writeOutcome(data: state, response: httpAnswer(403))) {
            XCTAssertNil($0 as? HiddenFilmsWriteRefused)
        }
        XCTAssertThrowsError(try HttpHiddenFilmsClient.writeOutcome(data: state, response: URLResponse()))
    }
}
