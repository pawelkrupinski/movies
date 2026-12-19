import XCTest
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif
import KinowoTestSupport
@testable import KinowoCore

/// The conditional list fetch's two pure halves: the request it sends and what its answer comes to,
/// including the rule that an endpoint re-pointed mid-flight drops whatever came back.
final class ConditionalGetTests: XCTestCase {

    private struct Row: Codable, Equatable { let name: String }

    private let sent = URL(string: "https://kinowo.net/warszawa/api/repertoire")!
    private let other = URL(string: "https://kinowo.net/krakow/api/repertoire")!
    private let rows = Data(#"[{"name":"A"},{"name":"B"}]"#.utf8)

    private func reply(_ attempt: Result<(Data, URLResponse), Error>, current: URL? = nil) -> ConditionalGet.Reply<Row> {
        ConditionalGet.reply(attempt, sentURL: sent, currentURL: current ?? sent)
    }

    // MARK: - The request

    func testTheRequestCarriesTheStampOnlyWhenOneIsCached() {
        let stamped = ConditionalGet.request(url: sent, lastModified: "Sun, 25 May 2026 10:00:00 GMT")
        XCTAssertEqual(stamped.value(forHTTPHeaderField: "If-Modified-Since"), "Sun, 25 May 2026 10:00:00 GMT")
        XCTAssertEqual(stamped.value(forHTTPHeaderField: "User-Agent"), KinowoUserAgent.value)
        XCTAssertEqual(stamped.cachePolicy, .reloadIgnoringLocalCacheData)
        XCTAssertNil(ConditionalGet.request(url: sent, lastModified: nil).value(forHTTPHeaderField: "If-Modified-Since"))
    }

    // MARK: - The reply

    func testA304IsNotModified() {
        guard case .notModified = reply(.success((Data(), httpAnswer(304)))) else { return XCTFail("304") }
    }

    func testA2xxIsTheDecodedRowsWithTheBodyAndTheStampToCache() {
        guard case .fresh(let decoded, body: let body, lastModified: let stamp) = reply(.success((rows, httpAnswer(200, headers: ["Last-Modified": "lm"])))) else {
            return XCTFail("200")
        }
        XCTAssertEqual(decoded, [Row(name: "A"), Row(name: "B")])
        XCTAssertEqual(body, rows)
        XCTAssertEqual(stamp, "lm")
    }

    func testAnAnswerWithoutAStampIsStillFresh() {
        guard case .fresh(_, _, lastModified: let stamp) = reply(.success((rows, httpAnswer(200)))) else { return XCTFail("200") }
        XCTAssertNil(stamp)
    }

    func testErrorStatusesNonHttpAnswersAndBadBodiesFail() {
        let failing: [Result<(Data, URLResponse), Error>] = [
            .success((rows, httpAnswer(500))), .success((rows, httpAnswer(404))), .success((rows, URLResponse(url: URL(string: "https://kinowo.net")!, mimeType: nil, expectedContentLength: 0, textEncodingName: nil))),
            .success((Data("<html>".utf8), httpAnswer(200))), .failure(URLError(.notConnectedToInternet)),
        ]
        for attempt in failing {
            guard case .failed = reply(attempt) else { return XCTFail("\(attempt)") }
        }
    }

    func testARepointedEndpointDropsEverythingThatCameBack() {
        let landed: [Result<(Data, URLResponse), Error>] = [
            .success((rows, httpAnswer(200))), .success((Data(), httpAnswer(304))), .success((rows, httpAnswer(500))),
            .failure(URLError(.timedOut)),
        ]
        for attempt in landed {
            guard case .superseded = reply(attempt, current: other) else { return XCTFail("\(attempt)") }
        }
    }

    func testAnAttemptCapturesTheSuccessOrTheError() async throws {
        let ok = await Attempt.of { 7 }
        XCTAssertEqual(try ok.get(), 7)
        let failed: Result<Int, Error> = await Attempt.of { throw URLError(.cancelled) }
        XCTAssertThrowsError(try failed.get())
    }

    // MARK: - What a store does with an outcome

    func testAFreshBodyOrACachedOneReplacesTheCallersRows() {
        for outcome: ConditionalFetchOutcome<Row> in [.fresh([Row(name: "A")]), .notModified(cached: [Row(name: "A")])] {
            guard case .replaced(let rows) = outcome.adoption else { return XCTFail("\(outcome)") }
            XCTAssertEqual(rows, [Row(name: "A")])
        }
    }

    func testA304WithoutACachedBodyLeavesTheCallersCopyStanding() {
        guard case .standing = ConditionalFetchOutcome<Row>.notModified(cached: nil).adoption else { return XCTFail("304") }
    }

    func testASupersededAnswerIsDropped() {
        guard case .dropped = ConditionalFetchOutcome<Row>.superseded.adoption else { return XCTFail("superseded") }
    }
}
