import Foundation

/// What the process was launched with: its environment variables (the
/// `KINOWO_*` hooks the UI tests and the tuning screen use), the bundle holding
/// the app's resources and the app's version. Read ONCE at launch by
/// `LaunchEnvironment.read()` -- an `adapter` row of
/// `test/resources/design-rules.tsv` -- and passed down as this value; every
/// other file asks the value, never `ProcessInfo` or `Bundle.main`. Tests build
/// one from literals.
struct LaunchEnvironment: Sendable {
    /// The environment variables by name.
    let variables: [String: String]
    /// Where the bundled resources (the catalog seed) live; nil when there are none (tests).
    let resources: Bundle?
    /// `CFBundleShortVersionString`, "" when unknown.
    let appVersion: String

    init(variables: [String: String] = [:], resources: Bundle? = nil, appVersion: String = "") {
        self.variables = variables
        self.resources = resources
        self.appVersion = appVersion
    }

    /// Nothing set: the production behaviour of a launch with no hooks.
    static let empty = LaunchEnvironment()

    /// The hook `name`'s value, if it is set.
    func value(_ name: String) -> String? { variables[name] }

    /// Whether the hook `name` is set at all, to any value.
    func isSet(_ name: String) -> Bool { variables[name] != nil }

    /// Whether the hook `name` is set to exactly "1", the flag form the UI tests use.
    func isOn(_ name: String) -> Bool { variables[name] == "1" }

    /// The process's own launch environment, read once by the composition root.
    static func read() -> LaunchEnvironment {
        LaunchEnvironment(
            variables: hookVariables(),
            resources: Bundle.main,
            appVersion: bundleVersion ?? "")
    }

    /// The main bundle's marketing version, if it has one (a test runner's has none).
    fileprivate static var bundleVersion: String? { Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String }

    /// The `KINOWO_*` hooks swap production behaviour for fixtures, so a release build reads none (and
    /// carries no read of the environment: `IosLaunchEnvironmentDebugOnlySpec`).
    private static func hookVariables() -> [String: String] {
        #if DEBUG
        ProcessInfo.processInfo.environment
        #else
        [:]
        #endif
    }
}

extension KinowoUserAgent {
    /// This process's header, read once: the clients send it without holding the launch environment.
    static let value = value(
        appVersion: LaunchEnvironment.bundleVersion,
        osVersion: ProcessInfo.processInfo.operatingSystemVersion,
        on: device)
}
