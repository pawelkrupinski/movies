import java.io.File
import java.util.Properties

// Applied by build.gradle.kts (`apply(from = "emulator-tasks.gradle.kts")`).
//
// ── Emulator helpers ────────────────────────────────────────────────────────
// `./gradlew runOnEmulator`   — boot an AVD if needed, install, launch, stream
//                               the app's logcat, AND keep watching src/main:
//                               whenever this terminal is focused and sources
//                               changed, rebuild + redeploy (only if it
//                               compiles). Ctrl+C to stop.
// `./gradlew debugOnEmulator` — boot/install/launch waiting for a debugger and
//                               wire up JDWP so an IDE or jdb can attach.
// `./gradlew bootEmulator`    — just the boot half.
// Pick a different AVD with `-Pavd=<name>` (default `kinowo`); change the JDWP
// port with `-PdebugPort=<n>` (default 5005). The auto-redeploy only fires
// while the launching terminal is frontmost — override the match that decides
// "is the terminal focused" with `-PfocusApp=<AppName>` (comma-separated).
//
// The adb path / AVD name are resolved here at configuration time and captured
// as plain values. The adb-shelling helpers are classes below, built inside
// each task action from those values: no action references the Project or this
// script, so the tasks stay configuration-cache compatible (a script-level fun
// is exactly what the config cache can't serialise).

/** Runs a command, returning its trimmed combined output. */
object Shell {
    fun run(vararg args: String): String {
        val process = ProcessBuilder(*args).redirectErrorStream(true).start()
        val out = process.inputStream.bufferedReader().use { it.readText() }
        process.waitFor()
        return out.trim()
    }
}

/** What a launch opens: the app, or its non-prod showtime tuning screen. */
enum class LaunchScreen { App, Tuning }

/** Whether the launched process waits for a debugger to attach. */
enum class Debugger { None, Wait }

/** The Android SDK's adb, or a build failure naming the missing SDK once it is used. */
class Adb(private val exe: String?, private val noSdkMessage: String) {
    private fun exeOrFail(): String = exe ?: throw GradleException(noSdkMessage)

    fun run(vararg args: String): String = Shell.run(exeOrFail(), *args)

    fun start(vararg args: String): Process =
        ProcessBuilder(exeOrFail(), *args).redirectErrorStream(true).start()

    fun readySerials(): List<String> =
        run("devices").lines().drop(1).filter { it.endsWith("\tdevice") }.map { it.substringBefore("\t") }

    fun emulatorSerials(): List<String> = readySerials().filter { it.startsWith("emulator-") }

    fun bootedEmulator(): String? =
        emulatorSerials().firstOrNull { run("-s", it, "shell", "getprop", "sys.boot_completed") == "1" }

    /** The one emulator to launch on, whether or not it finished booting. */
    fun launchTarget(): String =
        emulatorSerials().firstOrNull() ?: throw GradleException("No booted emulator to launch on.")

    /** `am start` of [component]; `-D` makes the process wait for a debugger. */
    fun startApp(serial: String, component: String, screen: LaunchScreen, debugger: Debugger) {
        val args = mutableListOf("-s", serial, "shell", "am", "start")
        if (debugger == Debugger.Wait) args += "-D"
        args += listOf("-n", component)
        // `-Ptuning` launches the non-prod showtime tuning screen via the
        // `kinowo_tuning` intent extra (DEBUG-gated in MainActivity).
        if (screen == LaunchScreen.Tuning) args += listOf("--ez", "kinowo_tuning", "true")
        run(*args.toTypedArray())
    }

    /** The app's pid, polled because `am start` returns before the process is necessarily up. */
    fun pidOf(serial: String, appPackage: String): String {
        var pid = ""
        val deadline = System.currentTimeMillis() + PID_WAIT_MS
        while (pid.isEmpty() && System.currentTimeMillis() < deadline) {
            pid = run("-s", serial, "shell", "pidof", appPackage).split(Regex("\\s+")).firstOrNull().orEmpty()
            if (pid.isEmpty()) Thread.sleep(PID_POLL_MS)
        }
        return pid
    }

    companion object {
        private const val PID_WAIT_MS = 20_000L
        private const val PID_POLL_MS = 500L
        const val BOOT_WAIT_SECONDS = 180L
        const val BOOT_POLL_MS = 3_000L
    }
}

/**
 * The app on one emulator, with a logcat tail restartable across redeploys.
 * Each (re)launch kills the previous tail and starts a fresh `logcat --pid=<pid>`
 * in a daemon thread. pid is re-resolved every launch because a reinstall hands
 * the app a new pid. Clearing the buffer first scopes the stream to the current run.
 */
class RunningApp(
    private val adb: Adb,
    private val serial: String,
    private val appPackage: String,
    private val component: String,
    private val screen: LaunchScreen,
    private val log: (String) -> Unit,
) {
    private var logcat: Process? = null

    /** Stops the running app, then launches it afresh. */
    fun relaunch() {
        adb.run("-s", serial, "shell", "am", "force-stop", appPackage)
        launch()
    }

    fun launch() {
        logcat?.destroy()
        adb.run("-s", serial, "logcat", "-c")
        adb.startApp(serial, component, screen, Debugger.None)
        val pid = adb.pidOf(serial, appPackage)
        if (pid.isEmpty()) {
            log("⚠  $appPackage isn't running (crash on launch?) — fix it and save, I'll rebuild.")
            logcat = null
            return
        }
        val tail = adb.start("-s", serial, "logcat", "--pid=$pid")
        logcat = tail
        Thread { tail.inputStream.bufferedReader().forEachLine(log) }
            .also { it.isDaemon = true; it.start() }
    }
}

/**
 * Whether THIS terminal is frontmost (macOS), so saving in the editor never
 * triggers a build until you switch back here to look. The frontmost app's
 * display name comes from `lsappinfo` (no Automation/TCC prompt, unlike
 * AppleScript). It is matched against terminal names seeded from $TERM_PROGRAM,
 * plus whatever app is frontmost when watching starts (this terminal, since you
 * just launched) so it works for any terminal without config. Override with
 * `-PfocusApp=Name1,Name2`.
 */
class TerminalFocus(private val override: String?, termProgram: String?) {
    private val tokens: MutableList<String> =
        if (!override.isNullOrBlank()) {
            override.split(",").map { it.trim().lowercase() }.filter { it.isNotBlank() }.toMutableList()
        } else {
            val known = listOf("terminal", "iterm", "ghostty", "warp", "hyper", "alacritty", "kitty", "wezterm", "tabby")
            // VS Code's integrated terminal reports "Code"
            (known + listOfNotNull("code".takeIf { termProgram == "vscode" })).toMutableList()
        }

    val description: String get() = tokens.joinToString("/")

    fun frontmostApp(): String {
        val asn = Shell.run("lsappinfo", "front").trim('"')
        if (asn.isEmpty()) return ""
        val info = Shell.run("lsappinfo", "info", "-only", "name", asn)
        return Regex("\"LSDisplayName\"=\"(.*)\"").find(info)?.groupValues?.get(1) ?: ""
    }

    /** Adds the app frontmost at startup, unless it is the emulator window or already covered. */
    fun seedWith(startupFront: String) {
        val front = startupFront.lowercase()
        val isEmulator = front.contains("qemu") || front.contains("emulator")
        if (override.isNullOrBlank() && front.isNotBlank() && !isEmulator && tokens.none { front.contains(it) }) {
            tokens.add(front)
        }
    }

    fun focused(): Boolean {
        val front = frontmostApp().lowercase()
        return front.isNotEmpty() && tokens.any { front.contains(it) }
    }
}

/** Watches [watchDir] and, while the terminal is focused, rebuilds and redeploys on change. */
class Redeployer(
    private val app: RunningApp,
    private val focus: TerminalFocus,
    private val watchDir: String,
    private val gradlew: String,
    private val rootDir: String,
    private val log: (String) -> Unit,
) {
    private companion object {
        const val SCAN_EVERY_MS = 200L
    }

    private fun newestSourceMtime(): Long =
        File(watchDir).walkTopDown().filter { it.isFile }.maxOfOrNull { it.lastModified() } ?: 0L

    // Child Gradle invocation (separate daemon — this build is still alive in
    // the watch loop). `-q` keeps a green build silent; compile errors and
    // BUILD FAILED still print.
    private fun rebuild(): Boolean {
        val process = ProcessBuilder(gradlew, ":app:installDebug", "-q")
            .directory(File(rootDir))
            .redirectErrorStream(true)
            .start()
        process.inputStream.bufferedReader().forEachLine(log)
        return process.waitFor() == 0
    }

    private fun redeploy() {
        log("↻  Change detected — rebuilding & reinstalling…")
        if (rebuild()) {
            app.relaunch()
            log("✓  Redeployed.\n")
        } else {
            log("✗  Build failed — left the running build in place. Fix & save to retry.\n")
        }
    }

    fun watchForever() {
        var lastBuilt = newestSourceMtime()
        val quietMs = 250L // let a burst of saves settle before building
        while (true) {
            Thread.sleep(SCAN_EVERY_MS)
            // Cheap local-FS scan first; only pay for the focus check (two
            // lsappinfo spawns) once there's actually a change waiting.
            val newest = newestSourceMtime()
            if (newest <= lastBuilt || System.currentTimeMillis() - newest < quietMs) continue
            if (!focus.focused()) continue
            redeploy()
            lastBuilt = newestSourceMtime()
        }
    }
}

// Source build of the adb command line, then `Adb.run(...)` it. `am`/`devices`/etc.
val adbExe: String? = run {
    val props = Properties()
    val lp = rootProject.file("local.properties")
    if (lp.exists()) lp.inputStream().use { props.load(it) }
    val sdk = props.getProperty("sdk.dir")
        ?: System.getenv("ANDROID_HOME")
        ?: System.getenv("ANDROID_SDK_ROOT")
    sdk?.let { "$it/platform-tools/adb" }
}
val emulatorExe: String? = adbExe?.removeSuffix("/platform-tools/adb")?.let { "$it/emulator/emulator" }
val emulatorAvd: String = findProperty("avd")?.toString() ?: "kinowo"
val emulatorLogFile = layout.buildDirectory.file("emulator.log")
val debugJdwpPort: String = findProperty("debugPort")?.toString() ?: "5005"
val appId = "net.pawel.kinowo"
// Explicit class form: the activity lives in the `pl.kinowo` namespace, which
// now differs from the applicationId, so the `.MainActivity` shorthand (which
// resolves relative to the applicationId) would point at the wrong class.
val mainComponent = "$appId/pl.kinowo.MainActivity"
val noSdkMessage = "Android SDK not found — set sdk.dir in local.properties or ANDROID_HOME / ANDROID_SDK_ROOT."
// The physical-device task (device-tasks.gradle.kts) reads the same SDK and app identity.
extra["adbExe"] = adbExe
extra["appPackage"] = appId
extra["mainComponent"] = mainComponent
extra["noSdkMessage"] = noSdkMessage

tasks.register("bootEmulator") {
    group = "emulator"
    description = "Boot the '$emulatorAvd' AVD (override with -Pavd=<name>) unless an emulator is already running."
    val adbPath = adbExe
    val emu = emulatorExe
    val avd = emulatorAvd
    val logProvider = emulatorLogFile
    val noSdk = noSdkMessage
    doLast {
        val adb = Adb(adbPath, noSdk)
        if (emu == null) throw GradleException(noSdk)
        adb.run("start-server")

        adb.bootedEmulator()?.let {
            logger.lifecycle("✓ Emulator already booted: $it")
            return@doLast
        }

        val avds = Shell.run(emu, "-list-avds").lines().map { it.trim() }.filter { it.isNotEmpty() }
        if (avd !in avds) {
            throw GradleException("AVD '$avd' not found. Available: ${avds.joinToString(", ")}. Override with -Pavd=<name>.")
        }

        val log = logProvider.get().asFile.apply { parentFile.mkdirs() }
        logger.lifecycle("Booting AVD '$avd' (log → $log)…")
        ProcessBuilder(emu, "-avd", avd)
            .redirectOutput(ProcessBuilder.Redirect.appendTo(log))
            .redirectErrorStream(true)
            .start()

        val deadline = System.currentTimeMillis() + Adb.BOOT_WAIT_SECONDS * 1_000
        var serial: String? = null
        while (serial == null && System.currentTimeMillis() < deadline) {
            Thread.sleep(Adb.BOOT_POLL_MS)
            serial = adb.bootedEmulator()
        }
        serial ?: throw GradleException("AVD '$avd' didn't finish booting within ${Adb.BOOT_WAIT_SECONDS}s (see $log).")
        logger.lifecycle("✓ Emulator booted: $serial")
    }
}

// The device must exist before `installDebug` runs.
tasks.matching { it.name == "installDebug" }.configureEach { mustRunAfter("bootEmulator") }

tasks.register("runOnEmulator") {
    group = "emulator"
    description = "Boot/install/launch, stream logcat, and auto-rebuild + redeploy on source changes while this terminal is focused. Pass -Ptuning to launch into the showtime tuning screen."
    dependsOn("bootEmulator", "installDebug")
    val adbPath = adbExe
    val appPkg = appId
    val component = mainComponent
    val noSdk = noSdkMessage
    // Captured at configuration time so the action stays config-cache clean.
    val gradlew = rootProject.file("gradlew").absolutePath
    val rootDirPath = rootProject.projectDir.absolutePath
    val watchDir = layout.projectDirectory.dir("src/main").asFile.absolutePath
    val focusOverride = findProperty("focusApp")?.toString()
    val launchScreen = if (project.hasProperty("tuning")) LaunchScreen.Tuning else LaunchScreen.App
    val termProgram: String? = System.getenv("TERM_PROGRAM")
    doLast {
        val log: (String) -> Unit = { logger.lifecycle(it) }
        val adb = Adb(adbPath, noSdk)
        val serial = adb.launchTarget()
        val app = RunningApp(adb, serial, appPkg, component, launchScreen, log)
        val focus = TerminalFocus(focusOverride, termProgram)

        log("Launching $component on $serial…")
        app.launch()

        val startupFront = focus.frontmostApp()
        focus.seedWith(startupFront)
        log("\n👀 Watching src/main — I'll rebuild + redeploy when this terminal is focused and sources changed.")
        log("   Focus match: ${focus.description}  (frontmost now: \"$startupFront\")")
        log("   Not detecting your terminal? Re-run with -PfocusApp=<AppName>. Ctrl+C to stop.\n")
        Redeployer(app, focus, watchDir, gradlew, rootDirPath, log).watchForever()
    }
}

tasks.register("debugOnEmulator") {
    group = "emulator"
    description = "Boot/install as runOnEmulator, but launch waiting for a debugger and forward JDWP (port -PdebugPort=, default 5005). Pass -Ptuning to launch into the showtime tuning screen."
    dependsOn("bootEmulator", "installDebug")
    val adbPath = adbExe
    val appPkg = appId
    val component = mainComponent
    val port = debugJdwpPort
    val sourcePath = layout.projectDirectory.dir("src/main/java").asFile.absolutePath
    val noSdk = noSdkMessage
    val launchScreen = if (project.hasProperty("tuning")) LaunchScreen.Tuning else LaunchScreen.App
    doLast {
        val adb = Adb(adbPath, noSdk)
        val serial = adb.launchTarget()

        // `-D` makes the app process spawn and block until a debugger attaches.
        logger.lifecycle("Launching $component on $serial (waiting for debugger)…")
        adb.startApp(serial, component, launchScreen, Debugger.Wait)

        val pid = adb.pidOf(serial, appPkg)
        if (pid.isEmpty()) throw GradleException("Couldn't find a running $appPkg process to debug (is the launch crashing?).")

        // Map a fixed local TCP port onto the app's JDWP channel so any JDWP
        // client (IDE or jdb) can reach it at localhost:$port.
        adb.run("-s", serial, "forward", "tcp:$port", "jdwp:$pid")

        val jdbCmd = "jdb -connect com.sun.jdi.SocketAttach:hostname=localhost,port=$port -sourcepath $sourcePath"
        logger.lifecycle(
            """
            |
            |Debug session ready — $appPkg (pid $pid) is paused waiting for a debugger.
            |JDWP is forwarded to localhost:$port.
            |
            |Attach one of these:
            |  • IntelliJ / Android Studio: Run ▸ Attach Debugger to Android Process ▸ $appPkg
            |        (or a 'Remote JVM Debug' run config → host localhost, port $port, then Debug)
            |  • Terminal (jdb): run this in your own shell (Gradle can't host its prompt):
            |        $jdbCmd
            |
            |The app resumes as soon as a debugger attaches. To free the port later:
            |        ${adbPath} -s $serial forward --remove tcp:$port
            """.trimMargin()
        )
    }
}
