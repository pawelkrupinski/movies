import XCTest
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoAuth

/// `HttpLanguageClient.push` must report a rejected PUT as a failure — a
/// 401/500 treated as success would drop the pick for good instead of
/// leaving it for `StateSyncService` to retry.
final class HttpLanguageClientTests: XCTestCase {

    override func tearDown() {
        URLProtocolStub.handler = nil
        super.tearDown()
    }

    private func client(answering statusCode: Int) -> HttpLanguageClient {
        URLProtocolStub.handler = { _ in .init(statusCode: statusCode, headers: [:], body: Data()) }
        return HttpLanguageClient(session: URLProtocolStub.session())
    }

    func testPushThrowsWhenTheServerRejectsIt() async {
        do {
            try await client(answering: 401).push("de")
            XCTFail("a 401 must not read as a successful push")
        } catch {}
    }

    /// Only a 400 (a language this server does not know) is refused for good —
    /// a different error from one worth retrying, so the caller can stop. A 403
    /// in particular is as likely a Cloudflare challenge in front of the app.
    /// Every status is a row of the repo's retry-classification table, which
    /// the web and Android hold their own rule to as well.
    func testPushSettlesEveryStatusAsTheRetryClassificationTableSays() async throws {
        try await assertEveryCallSettlesAsTheTableSays(
            source: "user-state:language-push",
            isPermanent: LanguagePushRefused.isPermanent,
            refusedStatus: { ($0 as? LanguagePushRefused)?.statusCode },
            calls: [("push", { try await HttpLanguageClient(session: $0).push("de") })])
    }

    func testPushSucceedsOnA2xx() async throws {
        try await client(answering: 204).push("de")
    }

    /// Both halves of the language sync carry the app's User-Agent, as every
    /// other app request does — without it the server's route-usage stats file
    /// the app's PUT under "other", and an endpoint only the app calls can look
    /// retirable.
    func testFetchAndPushCarryTheAppUserAgent() async throws {
        let agents = LockedValue<[String?]>([])
        URLProtocolStub.handler = { request in
            agents.withLock { $0.append(request.value(forHTTPHeaderField: "User-Agent")) }
            return .init(statusCode: 200, headers: [:], body: Data("{\"language\":\"de\"}".utf8))
        }
        let client = HttpLanguageClient(session: URLProtocolStub.session())
        _ = try await client.fetch()
        try await client.push("de")
        XCTAssertEqual(agents.withLock { $0 }, [KinowoUserAgent.value, KinowoUserAgent.value])
    }

    // MARK: - What each answer means, as values

    func testAFetchIsOnlyReadFromA200() throws {
        try LanguageAnswer.requireFetched(httpAnswer(200))
        XCTAssertThrowsError(try LanguageAnswer.requireFetched(httpAnswer(204)))
        XCTAssertThrowsError(try LanguageAnswer.requireFetched(httpAnswer(500)))
        XCTAssertThrowsError(try LanguageAnswer.requireFetched(URLResponse()))
    }

    func testAPushIsAcceptedOn2xxRefusedOn400AndRetryableOtherwise() throws {
        try LanguageAnswer.requirePushed(httpAnswer(204))
        XCTAssertThrowsError(try LanguageAnswer.requirePushed(httpAnswer(400))) {
            XCTAssertEqual($0 as? LanguagePushRefused, LanguagePushRefused(statusCode: 400))
        }
        for status in [401, 403, 500] {
            XCTAssertThrowsError(try LanguageAnswer.requirePushed(httpAnswer(status))) {
                XCTAssertNil($0 as? LanguagePushRefused, "\(status) is worth a retry")
            }
        }
        XCTAssertThrowsError(try LanguageAnswer.requirePushed(URLResponse()))
    }
}
