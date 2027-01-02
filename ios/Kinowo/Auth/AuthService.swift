import Foundation
import AuthenticationServices
import Observation

@MainActor
@Observable
final class AuthService: NSObject {
    var user: UserProfile?
    var isLoading = false
    /// The last sign-in failed (see `SignInAttempt`); the sign-in screen says so and clears it.
    var signInFailed = false

    /// Armed when a sign-in starts so the post-OAuth foreground doesn't re-fire
    /// the nearer-city prompt the user already answered. Read by `ContentView`.
    let citySwitchSuppressor = CitySwitchSuppressor()

    private let account: AccountClient
    @ObservationIgnored private var webAuthSession: ASWebAuthenticationSession?

    /// The app's own: the real transport. Built here, not in `KinowoApp`, so the composition root
    /// takes on no new collaborator (its fan-out is frozen).
    static func live() -> AuthService { AuthService(transport: URLSessionAuthTransport()) }

    init(transport: AuthTransport) {
        self.account = AccountClient(transport: transport)
        super.init()
    }

    // MARK: - Web OAuth (Google / Facebook)

    func signInWithGoogle() async {
        await signInWithWeb(provider: "google")
    }

    func signInWithFacebook() async {
        await signInWithWeb(provider: "facebook")
    }

    private func signInWithWeb(provider: String) async {
        // The auth sheet briefly backgrounds the app; skip the nearer-city
        // check that the return-to-foreground would otherwise re-fire.
        citySwitchSuppressor.suppressNextCheck()
        isLoading = true
        defer { isLoading = false }
        // The PKCE-style verifier (see `PkceVerifier`): only its challenge
        // leaves the app now; the verifier itself goes to `/auth/exchange`, and
        // lives exactly as long as this sign-in.
        let verifier = PkceVerifier.newVerifier()
        signInFailed = await SignInAttempt.failed(provider: provider) {
            let url = try NativeSignIn.requireStartURL(base: kinowoBaseURL, provider: provider, verifier: verifier)
            let callback = try await webCallback(from: url)
            try await exchangeCode(try NativeSignIn.code(in: callback), verifier: verifier)
        }
    }

    /// Presents the web sign-in sheet at `url` and answers with the `kinowo://` URL it ends on.
    private func webCallback(from url: URL) async throws -> URL {
        try await withCheckedThrowingContinuation { (cont: CheckedContinuation<URL, Error>) in
            let webAuth = ASWebAuthenticationSession(url: url, callbackURLScheme: "kinowo") { [weak self] url, error in
                self?.webAuthSession = nil
                cont.resume(with: NativeSignIn.callbackResult(url: url, error: error))
            }
            webAuth.presentationContextProvider = self
            webAuth.prefersEphemeralWebBrowserSession = false
            self.webAuthSession = webAuth
            webAuth.start()
        }
    }

    // MARK: - Apple Sign-In

    @ObservationIgnored private var appleSignInContinuation: CheckedContinuation<ASAuthorization, Error>?

    func signInWithApple() async {
        // The Apple sheet briefly backgrounds the app; skip the nearer-city
        // check that the return-to-foreground would otherwise re-fire.
        citySwitchSuppressor.suppressNextCheck()
        isLoading = true
        defer { isLoading = false }
        signInFailed = await SignInAttempt.failed(provider: "apple") {
            let authorization = try await withCheckedThrowingContinuation { (cont: CheckedContinuation<ASAuthorization, Error>) in
                appleSignInContinuation = cont
                let request = ASAuthorizationAppleIDProvider().createRequest()
                request.requestedScopes = [.fullName, .email]
                let controller = ASAuthorizationController(authorizationRequests: [request])
                controller.delegate = self
                controller.performRequests()
            }
            let credential = authorization.credential as? ASAuthorizationAppleIDCredential
            let name = credential?.fullName
            let apple = try AppleSignIn.from(identityToken: credential?.identityToken,
                                             givenName: name?.givenName, familyName: name?.familyName)
            try await sendToken(provider: "apple", token: apple.token, fullName: apple.fullName)
        }
    }

    // MARK: - Server communication

    private func exchangeCode(_ code: String, verifier: String) async throws {
        try await adoptUser(from: AuthRequests.exchange(base: kinowoBaseURL, body: try NativeSignIn.exchangeBody(code: code, verifier: verifier)))
    }

    private func sendToken(provider: String, token: String, fullName: String? = nil) async throws {
        var body: [String: String] = ["provider": provider, "token": token]
        if let name = fullName { body["fullName"] = name }
        try await adoptUser(from: AuthRequests.token(base: kinowoBaseURL, body: try JSONEncoder().encode(body)))
    }

    /// Sends a sign-in request and adopts the profile the server answers with.
    private func adoptUser(from request: URLRequest) async throws {
        self.user = try await account.signIn(request)
    }

    func fetchMe() async {
        if let profile = await account.me(base: kinowoBaseURL) { self.user = profile }
    }

    func checkSession() async {
        await fetchMe()
    }

    func signOut() async {
        await account.signOut(base: kinowoBaseURL)
        user = nil
    }

    /// Deletes the account and signs out, or, when the server did not delete it (see
    /// `AccountClient.deleteAccount`), keeps the user signed in and returns false.
    func deleteAccount() async -> Bool {
        guard await account.deleteAccount(base: kinowoBaseURL) else { return false }
        user = nil
        return true
    }
}

// MARK: - ASWebAuthenticationPresentationContextProviding

extension AuthService: ASWebAuthenticationPresentationContextProviding {
    func presentationAnchor(for session: ASWebAuthenticationSession) -> ASPresentationAnchor {
        UIApplication.shared.connectedScenes
            .compactMap { $0 as? UIWindowScene }
            .first?.windows.first { $0.isKeyWindow } ?? ASPresentationAnchor()
    }
}

// MARK: - ASAuthorizationControllerDelegate
// The SDK declares the delegate main-actor (NS_SWIFT_UI_ACTOR), so its callbacks
// share `AuthService`'s isolation and touch the continuation directly.

extension AuthService: ASAuthorizationControllerDelegate {
    func authorizationController(controller: ASAuthorizationController, didCompleteWithAuthorization authorization: ASAuthorization) {
        appleSignInContinuation?.resume(returning: authorization)
        appleSignInContinuation = nil
    }

    func authorizationController(controller: ASAuthorizationController, didCompleteWithError error: Error) {
        appleSignInContinuation?.resume(throwing: error)
        appleSignInContinuation = nil
    }
}
