import Foundation
import XCTest
import KinowoTestSupport
@testable import KinowoCore
@testable import KinowoAuth

/// Answers each request with the next scripted status, or fails it, and keeps what was asked of it.
private final class ScriptedAuthTransport: AuthTransport {
    private struct State { var requests: [URLRequest] = []; var wipes: [URL] = [] }
    private let state = LockedValue(State())
    private let status: Int?
    private let body: Data

    init(status: Int?, body: String = "") {
        self.status = status
        self.body = Data(body.utf8)
    }

    var requests: [URLRequest] { state.withLock { $0.requests } }
    var wipes: [URL] { state.withLock { $0.wipes } }

    func send(_ request: URLRequest) async throws -> (data: Data, response: HTTPURLResponse) {
        state.withLock { $0.requests.append(request) }
        guard let status else { throw URLError(.notConnectedToInternet) }
        return (body, HTTPURLResponse(url: request.url!, statusCode: status, httpVersion: nil, headerFields: nil)!)
    }

    func forgetCookies(for base: URL) { state.withLock { $0.wipes.append(base) } }
}

/// The sign-in decisions of `AccountClient` over a scripted transport: what counts as signed in,
/// signed out and deleted, and when the session cookies are wiped.
final class AccountClientTests: XCTestCase {
    private let base = URL(string: "https://kinowo.test")!
    private let profile = #"{"displayName":"Ada","email":null,"avatarUrl":null,"provider":"google"}"#

    private func client(_ transport: ScriptedAuthTransport) -> AccountClient { AccountClient(transport: transport) }

    func testASuccessfulSignInYieldsTheProfileTheServerSent() async throws {
        let transport = ScriptedAuthTransport(status: 200, body: profile)
        let user = try await client(transport).signIn(AuthRequests.token(base: base, body: Data()))
        XCTAssertEqual(user.displayName, "Ada")
        XCTAssertEqual(user.provider, "google")
        XCTAssertEqual(transport.requests.map { $0.url?.path }, ["/auth/token"])
    }

    func testARejectedSignInThrowsAndAdoptsNothing() async {
        let transport = ScriptedAuthTransport(status: 401, body: profile)
        do {
            _ = try await client(transport).signIn(AuthRequests.token(base: base, body: Data()))
            XCTFail("a 401 must not sign in")
        } catch {
            XCTAssertEqual((error as? URLError)?.code, .userAuthenticationRequired)
        }
    }

    func testASignInAnsweredWithoutAProfileThrows() async {
        let transport = ScriptedAuthTransport(status: 200, body: "not json")
        do {
            _ = try await client(transport).signIn(AuthRequests.exchange(base: base, body: Data()))
            XCTFail("an undecodable answer must not sign in")
        } catch {}
    }

    func testMeIsTheProfileOnlyOnA200() async {
        let signedIn = await client(ScriptedAuthTransport(status: 200, body: profile)).me(base: base)
        let signedOut = await client(ScriptedAuthTransport(status: 401, body: profile)).me(base: base)
        let offline = await client(ScriptedAuthTransport(status: nil)).me(base: base)
        XCTAssertEqual(signedIn?.displayName, "Ada")
        XCTAssertNil(signedOut)
        XCTAssertNil(offline)
    }

    func testSignOutWipesTheCookiesEvenWhenTheServerCannotBeReached() async {
        let transport = ScriptedAuthTransport(status: nil)
        await client(transport).signOut(base: base)
        XCTAssertEqual(transport.requests.map { $0.url?.path }, ["/auth/logout"])
        XCTAssertEqual(transport.wipes, [base])
    }

    func testA2xxIsADeletedAccountAndWipesTheCookies() async {
        let transport = ScriptedAuthTransport(status: 204)
        let deleted = await client(transport).deleteAccount(base: base)
        XCTAssertTrue(deleted)
        XCTAssertEqual(transport.requests.map { $0.httpMethod }, ["DELETE"])
        XCTAssertEqual(transport.requests.map { $0.url?.path }, ["/api/me"])
        XCTAssertEqual(transport.wipes, [base])
    }

    func testAnythingButA2xxIsNotADeletedAccountAndKeepsTheSession() async {
        for status in [401, 403, 500, 503] {
            let transport = ScriptedAuthTransport(status: status)
            let deleted = await client(transport).deleteAccount(base: base)
            XCTAssertFalse(deleted, "\(status): the server kept the account")
            XCTAssertEqual(transport.wipes, [], "\(status)")
        }
    }

    func testANetworkErrorIsNotADeletedAccount() async {
        let transport = ScriptedAuthTransport(status: nil)
        let deleted = await client(transport).deleteAccount(base: base)
        XCTAssertFalse(deleted)
        XCTAssertEqual(transport.wipes, [])
    }
}
