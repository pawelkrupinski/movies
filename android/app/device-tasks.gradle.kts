// Applied by build.gradle.kts (`apply(from = "device-tasks.gradle.kts")`, after
// emulator-tasks.gradle.kts, whose `extra` properties it reads, and with
// `hasReleaseSigning` / `vaultRoute` set by build.gradle.kts).
//
/** adb, and the choice of which attached physical device a run targets. */
class PhysicalDevice(private val adb: String) {
    fun sh(vararg args: String): String {
        val p = ProcessBuilder(adb, *args).redirectErrorStream(true).start()
        val out = p.inputStream.bufferedReader().use { it.readText() }
        p.waitFor()
        return out.trim()
    }

    fun install(serial: String, apk: java.io.File): String =
        sh("-s", serial, "install", "-r", "-d", apk.absolutePath)

    /** [override], else the one physical device attached, or a build failure saying what to do. */
    fun pick(override: String?): String {
        // Connected, ready devices that aren't emulators — `runOnDevice` is the
        // physical-phone counterpart to the emulator tasks. Works over USB or
        // over WiFi (`adb pair` + `adb connect`); adb doesn't distinguish.
        val ready = sh("devices").lines().drop(1)
            .filter { it.endsWith("\tdevice") }
            .map { it.substringBefore("\t") }
        val physical = ready.filter { !it.startsWith("emulator-") }
        // A WiFi phone is listed TWICE: once as `host:port` and once as its mDNS
        // service name (`adb-<serial>-<suffix>._adb-tls-connect._tcp`). One phone,
        // two transports — so `singleOrNull()` would refuse to pick. Prefer the
        // `host:port` form and drop the mDNS aliases; keep the aliases only when
        // there's no addressable form at all (mDNS auto-connect with no explicit
        // `adb connect`), so a WiFi-only device still resolves.
        val candidates = physical.filterNot { it.contains("._tcp") }.ifEmpty { physical }
        return override ?: candidates.singleOrNull() ?: throw GradleException(
            if (candidates.isEmpty())
                "No physical device found (adb sees: ${ready.joinToString(", ").ifEmpty { "nothing" }}). " +
                    "Over USB: enable USB debugging and accept the on-device prompt. " +
                    "Over WiFi: enable Wireless debugging, then `adb pair <ip>:<pairing-port> <code>` " +
                    "and `adb connect <ip>:<port>`."
            else
                "More than one device attached (${candidates.joinToString(", ")}). Pick one with -Pserial=<serial>."
        )
    }
}

// ── Physical-device run (releaseFast / non-debug) ────────────────────────────
// `./gradlew runOnDevice` — build the signed `releaseFast` APK (the public,
// tuning-free `release` but with R8 minification OFF so it builds fast — NOT
// the debug build the emulator tasks use), install it on an attached phone —
// USB or WiFi, see below — and launch it. Prod `release` stays minified; this is just for a quick
// on-device smoke test. Needs release signing, the same key Play uses — an
// unsigned build can't be installed — so run it through the vault route:
// `../scripts/android-signed ./gradlew runOnDevice` (the devpanel does).
// Targets the one physical device by default; with more than one attached,
// pick it with `-Pserial=<serial>` (emulators ignored).
//
// WiFi works with no extra flags: on the phone enable Settings → Developer
// options → Wireless debugging, pair this machine once with
// `adb pair <ip>:<pairing-port> <6-digit-code>`, then `adb connect <ip>:<port>`
// (the ports differ; `adb mdns services` lists the connect one). The pairing is
// remembered, so later sessions only need `adb connect`.
//
// Caveat: a phone carrying a Play-installed build refuses a local install as
// INSTALL_FAILED_VERSION_DOWNGRADE, because the local default versionCode
// (derived from mobile-version.txt) is below Play's (`-d` can't force it —
// that only works for debuggable builds). Pass a versionCode above the installed one:
// `KINOWO_VERSION_CODE=<play+1> ../scripts/android-signed ./gradlew runOnDevice`.
// That install still REPLACES the Play build and CLEARS ITS DATA: Play re-signs what
// it delivers with Play App Signing's key, so the local upload-key build counts as
// signed with a different key (the uninstall below). Play then cannot update the
// phone until the local build is uninstalled and the app reinstalled from Play.
//
// We `adb install` the assembled APK ourselves rather than depend on AGP's
// `installRelease`, so we can (a) install only to the chosen device and (b)
// recover from INSTALL_FAILED_UPDATE_INCOMPATIBLE — the device already holds a
// `pl.kinowo` signed with a different key (e.g. the debug build from the
// emulator tasks / Android Studio), which Android won't update in place — by
// uninstalling the old copy and reinstalling.
// emulator-tasks.gradle.kts and signing.gradle.kts set these.
val adbExe: String? by project.extra
val appPackage: String by project.extra
val mainComponent: String by project.extra
val hasReleaseSigning: Boolean by project.extra
val vaultRoute: String by project.extra
val noSdkMessage: String by project.extra

tasks.register("runOnDevice") {
    group = "device"
    description = "Install the signed, unminified release build (releaseFast) on an attached device (USB or WiFi) and launch it. Pick a device with -Pserial=<serial>."
    // Only build the APK when it can be signed; otherwise the doLast below
    // explains the missing-signing case instead of installing an unsigned APK.
    if (hasReleaseSigning) dependsOn("assembleReleaseFast")
    val adb = adbExe
    val appPkg = appPackage
    val component = mainComponent
    val signed = hasReleaseSigning
    val route = vaultRoute
    val serialOverride = findProperty("serial")?.toString()
    val noSdk = noSdkMessage
    // Captured at configuration time (a plain File) so the action stays
    // config-cache clean. assembleReleaseFast writes app-releaseFast.apk here.
    val apkDir = layout.buildDirectory.dir("outputs/apk/releaseFast").get().asFile
    doLast {
        if (adb == null) throw GradleException(noSdk)
        if (!signed) throw GradleException(
            "`release` is unsigned (no KINOWO_RELEASE_STORE_FILE), so it can't be installed — $route."
        )
        val phone = PhysicalDevice(adb)
        val serial = phone.pick(serialOverride)
        val apk = apkDir.listFiles { f -> f.isFile && f.extension == "apk" }?.firstOrNull()
            ?: throw GradleException("No APK in $apkDir — did assembleReleaseFast run?")

        logger.lifecycle("Installing ${apk.name} on $serial…")
        var out = phone.install(serial, apk)
        if (out.contains("INSTALL_FAILED_UPDATE_INCOMPATIBLE")) {
            // A differently-signed pl.kinowo is already installed; Android won't
            // update across signing keys. Uninstall it and reinstall — this
            // CLEARS that app's local data (hidden films, city, login).
            logger.lifecycle(
                "↻ Existing $appPkg is signed with a different key — uninstalling it " +
                    "(its app data will be cleared) and reinstalling…"
            )
            phone.sh("-s", serial, "uninstall", appPkg)
            out = phone.install(serial, apk)
        }
        if (!out.contains("Success")) throw GradleException("adb install failed on $serial:\n$out")

        logger.lifecycle("Launching $component on $serial…")
        phone.sh("-s", serial, "shell", "am", "start", "-n", component)
        logger.lifecycle("✓ Launched the release build on $serial.")
    }
}
