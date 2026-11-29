import java.io.File

// Applied first by build.gradle.kts (`apply(from = "signing.gradle.kts")`).

// Release signing comes ONLY from the Touch ID vault, as env vars — never a
// file beside this script. Locally, run Gradle through the vault route:
// `../scripts/android-signed ./gradlew <task>` (from android/) writes the upload
// keystore to an owner-only temp file and exports the KINOWO_RELEASE_* vars for
// that one command; the release lane (scripts/mobile-ship.sh) does the same
// (infra/version-dashboard/src/mobile-release/signing.ts, androidSigningEnv).
// CI exports the same names from its GitHub secrets. With no
// KINOWO_RELEASE_STORE_FILE at all, `release` stays unsigned so
// `assembleRelease` still builds for a smoke test (only signed builds are
// uploadable to Play, or installable by `runOnDevice`); a store file without
// its passwords, or one that isn't there, fails the build. Handed on through
// `extra` to build.gradle.kts (its `signingConfigs` block) and device-tasks.gradle.kts
// (the `runOnDevice` task).
val vaultRoute = "run Gradle through the vault route, `../scripts/android-signed ./gradlew <task>` " +
    "from android/ (signing comes only from the Touch ID vault)"
fun signingEnv(name: String): String? = System.getenv(name)?.takeIf { it.isNotBlank() }
val releaseStorePath: File? = signingEnv("KINOWO_RELEASE_STORE_FILE")?.let { rootProject.file(it) }
val releaseSecrets: Map<String, String?> =
    listOf("KINOWO_RELEASE_STORE_PASSWORD", "KINOWO_RELEASE_KEY_ALIAS", "KINOWO_RELEASE_KEY_PASSWORD")
        .associateWith { signingEnv(it) }
if (releaseStorePath != null) {
    if (!releaseStorePath.exists()) throw GradleException(
        "KINOWO_RELEASE_STORE_FILE names $releaseStorePath, which doesn't exist — $vaultRoute."
    )
    val missing = releaseSecrets.filterValues { it == null }.keys
    if (missing.isNotEmpty()) throw GradleException(
        "KINOWO_RELEASE_STORE_FILE is set but ${missing.joinToString(", ")} isn't — $vaultRoute."
    )
}
val hasReleaseSigning = releaseStorePath != null

// Google Play publishing (Gradle Play Publisher) reads a service-account JSON
// key, from the file KINOWO_PLAY_CREDENTIALS_FILE names — written from the
// vault's PLAY_SERVICE_ACCOUNT_JSON for the length of the build by the same vault
// route (the release lane, or scripts/android-signed). Unset, the play tasks stay
// unconfigured and fail fast only if invoked — a normal build never needs Play
// credentials; set to a file that isn't there, the build fails.
val playCredentialsFile: File? = signingEnv("KINOWO_PLAY_CREDENTIALS_FILE")?.let { path ->
    rootProject.file(path).also {
        if (!it.exists()) throw GradleException("KINOWO_PLAY_CREDENTIALS_FILE names $it, which doesn't exist — $vaultRoute.")
    }
}

extra["vaultRoute"] = vaultRoute
extra["releaseStorePath"] = releaseStorePath
extra["releaseSecrets"] = releaseSecrets
extra["hasReleaseSigning"] = hasReleaseSigning
extra["playCredentialsFile"] = playCredentialsFile
