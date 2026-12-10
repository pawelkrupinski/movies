import com.github.triplet.gradle.androidpublisher.ReleaseStatus
import java.io.File
import org.jetbrains.kotlin.gradle.dsl.JvmTarget

plugins {
    id("com.android.application")
    id("org.jetbrains.kotlin.plugin.compose")
    id("org.jetbrains.kotlin.plugin.serialization")
    id("com.github.triplet.play")
    // Consumes the :baselineprofile module's generated profile (see the
    // `baselineProfile` block) and adds the nonMinified*/benchmark* build types
    // that module profiles and measures.
    id("androidx.baselineprofile")
}

apply(from = "signing.gradle.kts")
val vaultRoute: String by extra
val releaseStorePath: File? by extra
val releaseSecrets: Map<String, String?> by extra
val hasReleaseSigning: Boolean by extra
val playCredentialsFile: File? by extra

// ── the one shared mobile version ─────────────────────────────────────────────
// /mobile-version.txt is the single source of truth for BOTH stores. Read here so
// a release never has to remember to edit Gradle as well; the iOS project is
// synced from the same file by scripts/mobile-release.sh.
val mobileVersion: String =
    rootProject.file("../mobile-version.txt").readText().trim()

// major*10000 + minor*100 + patch — monotonic for any sane version, and readable
// back (10400 → 1.4.0). Missing components count as 0, so "1.0" is 10000.
val mobileVersionCode: Int = mobileVersion.split(".")
    .map { it.toIntOrNull() ?: 0 }
    .let { (it + listOf(0, 0, 0)).take(3) }
    .let { (major, minor, patch) -> major * 10000 + minor * 100 + patch }

android {
    namespace = "pl.kinowo"
    compileSdk { version = release(37) { minorApiLevel = 1 } }
    // Pinned so the release `ndk { debugSymbolLevel }` extraction below actually
    // runs: AGP won't auto-download an NDK, and if the installed one doesn't
    // match the version AGP wants it silently skips symbol extraction (the AAB
    // ships without native symbols and Play warns). CI installs this exact
    // version via setup-android `packages`. Only release/tuneRelease/releaseFast
    // need it (debug's debugSymbolLevel is NONE), so a plain debug build on a
    // machine without this NDK is unaffected.
    ndkVersion = "29.0.14206865"

    defaultConfig {
        // The Play Store package name. Distinct from `namespace` (the Kotlin
        // package `pl.kinowo`, kept as-is): AGP lets the installed package id
        // differ from the code namespace, so renaming for Play doesn't move any
        // source files. Anything targeting the *installed* app (adb
        // install/launch below, the Play upload `packageName`) uses this id;
        // anything matching a FQCN (unit-test filters, the activity class) uses
        // the `pl.kinowo` namespace.
        applicationId = "net.pawel.kinowo"
        minSdk = 26
        targetSdk = 37
        // The marketing version comes from ONE file both stores read, so a release
        // shows the same number on Play and the App Store instead of two numbers
        // that drift the first time someone bumps one and forgets the other.
        // scripts/mobile-release.sh writes it; scripts/mobile_release_test.py guards it.
        versionName = mobileVersion
        // Play rejects re-uploading a versionCode, so a store release passes a
        // strictly increasing one via KINOWO_VERSION_CODE (scripts/mobile-ship.sh:
        // epoch seconds; android.yml: the run number, on a manual run only).
        // Otherwise it is DERIVED from the marketing version (1.4.0 → 10400), so a
        // push/PR CI build keeps the same code run to run and its release tasks
        // (R8, lint-vital, packaging) come from the build cache — see
        // AndroidBuildCacheVersionCodeSpec, and `buildConfig` staying off below.
        versionCode = System.getenv("KINOWO_VERSION_CODE")?.toIntOrNull() ?: mobileVersionCode
        testInstrumentationRunner = "androidx.test.runner.AndroidJUnitRunner"
    }

}

android {
    signingConfigs {
        if (hasReleaseSigning) {
            create("release") {
                storeFile = releaseStorePath
                storePassword = releaseSecrets["KINOWO_RELEASE_STORE_PASSWORD"]
                keyAlias = releaseSecrets["KINOWO_RELEASE_KEY_ALIAS"]
                keyPassword = releaseSecrets["KINOWO_RELEASE_KEY_PASSWORD"]
            }
        }
    }

    buildTypes {
        debug {
            // On-device instrumented tests (connectedDebugAndroidTest) install
            // the debug APK as net.pawel.kinowo, which collides with a
            // release-signed net.pawel.kinowo already on the device (runOnDevice
            // installs releaseFast) — the install fails with a signature
            // mismatch. Pass -PdebugSuffix (android/scripts/devtest.sh does) to
            // install the debug/test build as net.pawel.kinowo.debug so it
            // coexists. Off by default, so a plain debug build keeps the prod
            // applicationId.
            if (project.hasProperty("debugSuffix")) applicationIdSuffix = ".debug"
        }
    }
}

android {
    buildTypes {
        release {
            isMinifyEnabled = true
            isShrinkResources = true
            proguardFiles(
                getDefaultProguardFile("proguard-android-optimize.txt"),
                "proguard-rules.pro"
            )
            // Embed native debug symbols (for the prebuilt .so's our deps pull
            // in — androidx.graphics.path, datastore) into the AAB so Play can
            // symbolicate native crashes/ANRs. Without this Play warns "you've
            // not uploaded debug symbols". FULL keeps line numbers too; the
            // libs are tiny so the size cost is negligible. Inherited by
            // tuneRelease / releaseFast via their initWith(release).
            ndk {
                debugSymbolLevel = "FULL"
            }
            if (hasReleaseSigning) {
                signingConfig = signingConfigs.getByName("release")
            } else {
                logger.warn("kinowo: no release signing credentials — `release` build will be UNSIGNED (not uploadable to Play). To sign, $vaultRoute.")
            }
        }
        // A signed, minified build identical to `release` (so ~the same small
        // APK) EXCEPT it exposes the tweak screen + the "Kinowo Tune" launcher
        // icon. Built and published separately (GitHub release
        // `android-tune-latest`) so the public `release` / Play build stays clean.
        create("tuneRelease") {
            initWith(getByName("release"))
        }
        // The build `runOnDevice` installs: the public, tuning-free `release`
        // (signed, same applicationId) but with R8 minification + resource
        // shrinking OFF — those add ~tens of seconds and aren't worth it for a
        // local on-device smoke test. Prod `release` keeps minifying.
        create("releaseFast") {
            initWith(getByName("release"))
            isMinifyEnabled = false
            isShrinkResources = false
        }
    }

}

android {
    // The tweak-screen launcher (TuningLauncherActivity + its manifest entry)
    // and `TUNING_ENABLED = true` are shared by every build that enables
    // tuning — `debug` and `tuneRelease` — from one `src/tuning` source set, so
    // there's a single copy.
    sourceSets {
        // Test fixtures both the JVM and the on-device suites build ViewModels from.
        getByName("test") { kotlin.directories.add("src/sharedTest/java") }
        getByName("androidTest") { kotlin.directories.add("src/sharedTest/java") }
        // `kotlin`, not `java`: under AGP's built-in Kotlin a `java.srcDir`
        // never reaches the Kotlin compiler (see TuningLauncherCompiledTest).
        getByName("debug") {
            kotlin.directories.add("src/tuning/java")
            manifest.srcFile("src/tuning/AndroidManifest.xml")
        }
        getByName("tuneRelease") {
            kotlin.directories.add("src/tuning/java")
            manifest.srcFile("src/tuning/AndroidManifest.xml")
        }
        // The builds without the tweak screen get `TUNING_ENABLED = false`.
        getByName("release") { kotlin.directories.add("src/noTuning/java") }
        getByName("releaseFast") { kotlin.directories.add("src/noTuning/java") }
        // The androidx.baselineprofile plugin's build types — nonMinified<X> (the
        // profile generator's target) and benchmark<X> (the Macrobenchmark's),
        // copied from each release-like build type — get no tuning and the
        // fixture-server Application (src/benchmark/BenchmarkApplication.kt).
        configureEach {
            if (name.startsWith("nonMinified") || name.startsWith("benchmark")) {
                kotlin.directories.add("src/noTuning/java")
                kotlin.directories.add("src/benchmark/java")
                manifest.srcFile("src/benchmark/AndroidManifest.xml")
            }
        }
    }

}

android {
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    buildFeatures {
        compose = true
        // OFF: AGP writes versionCode into BuildConfig, so a per-build
        // versionCode would change the compile and Compose-mapping inputs of both
        // release variants and keep them out of the build cache (see
        // NoBuildConfigTest). The tuning switch is TUNING_ENABLED, from the
        // tuning/noTuning source sets.
        buildConfig = false
    }
    testOptions {
        unitTests {
            isReturnDefaultValues = true
            // Robolectric needs the merged resources/manifest on the JVM
            // classpath to render real Compose layouts off-device.
            isIncludeAndroidResources = true
        }
    }

    packaging {
        resources.excludes += "/META-INF/{AL2.0,LGPL2.1}"
    }

    // A call to a platform API newer than minSdk fails the release build: lint-vital
    // (which every assembleRelease / bundleRelease runs) checks only fatal issues, and
    // NewApi is not one by default. 2.0.16 shipped LocalDate.ofInstant (API 34) to a
    // minSdk-26 app and crashed on every phone below Android 14 (Play rejected it).
    lint {
        fatal += "NewApi"
    }

}

android {
    // Only the prod `release` variant may ever reach Play. `tuneRelease` and
    // `releaseFast` share the `net.pawel.kinowo` applicationId, so leaving their
    // Play tasks enabled would let a stray `publishBundle` (all-variants) push a
    // tweak/unminified build over the real listing — disable them explicitly.
    playConfigs {
        register("tuneRelease") { enabled.set(false) }
        register("releaseFast") { enabled.set(false) }
    }
}

// ── Google Play publishing (Gradle Play Publisher) ───────────────────────────
// `./gradlew publishReleaseBundle`  — build the signed AAB and upload it to the
//                                     `internal` track (what CI runs on a manual
//                                     release; see .github/workflows/android.yml).
// `./gradlew bootstrapReleaseListing` — download the CURRENT live store listing
//                                     (title/short/full description, graphics)
//                                     into src/main/play/ so you can edit it.
// `./gradlew publishReleaseListing`  — push ONLY the store listing/description
//                                     from src/main/play/ (see android/PLAY_PUBLISHING.md).
//                                     No-op if no metadata files exist, so it
//                                     never wipes the live listing blindly.
// `./gradlew promoteReleaseArtifact -Ptrack=production` — promote the latest
//                                     internal release to a wider track.
// All of these need the service-account key (playCredentialsFile above).
play {
    playCredentialsFile?.let { serviceAccountCredentials.set(it) }
    // Play requires an App Bundle, not an APK.
    defaultToAppBundles.set(true)
    // Land on the closed `internal` testing track, fully rolled out — matches
    // the manual-deploy behaviour we already had. Promote onward deliberately.
    track.set("internal")
    releaseStatus.set(ReleaseStatus.COMPLETED)
}

// The Baseline Profile `./gradlew :app:generateBaselineProfile` writes (from the
// :baselineprofile module's generator, on a connected device or emulator) lands in
// src/main/generated/baselineProfiles/ — merged into `main`, so release,
// tuneRelease and releaseFast all ship it as assets/dexopt/baseline.prof
// (BaselineProfileShippedTest). Never generated during an ordinary build.
baselineProfile {
    mergeIntoMain = true
    automaticGenerationDuringBuild = false
    // Profiled from `release` only; merged into `main`, so tuneRelease and
    // releaseFast ship the same profile without a generator of their own.
    variants {
        create("release") { from(project(":baselineprofile")) }
    }
}

// AGP 9 removed the `android.kotlinOptions` DSL; Kotlin compiler settings now
// live on the Kotlin Gradle extension's `compilerOptions`.
kotlin {
    compilerOptions {
        jvmTarget = JvmTarget.JVM_17
    }
}

val robolectricAndroidAll: Configuration = configurations.create("robolectricAndroidAll") { isTransitive = false }

dependencies {
    val composeBom = platform("androidx.compose:compose-bom:2026.11.01")
    implementation(composeBom)
    androidTestImplementation(composeBom)

    implementation("androidx.core:core-ktx:1.19.1")
    implementation("androidx.activity:activity-compose:1.13.0")
    implementation("androidx.lifecycle:lifecycle-runtime-ktx:2.11.1")
    implementation("androidx.lifecycle:lifecycle-viewmodel-compose:2.11.1")
    implementation("androidx.lifecycle:lifecycle-runtime-compose:2.11.1")

    implementation("androidx.compose.ui:ui")
    implementation("androidx.compose.ui:ui-graphics")
    implementation("androidx.compose.ui:ui-tooling-preview")
    implementation("androidx.compose.foundation:foundation")
    implementation("androidx.compose.material3:material3")

    implementation("androidx.navigation:navigation-compose:2.10.2")

    // Custom Tabs for the web OAuth sign-in flow (the Android analog of iOS's
    // ASWebAuthenticationSession): an in-app browser tab that shares no cookies
    // with the app, so sign-in completes via the kinowo:// deep-link + one-shot
    // exchange code.
    implementation("androidx.browser:browser:1.10.0")

    // One-shot coarse location for the first-launch city gate (nearest
    // supported city; denial falls back to an explicit pick).
    implementation("com.google.android.gms:play-services-location:21.4.0")

    // Play's "outdated SDK" scanner reads what is BUNDLED in the AAB, not what
    // we declare — and play-services-basement has declared androidx.fragment
    // 1.1.0 (2019) at every play-services-location release to date, which is
    // what got 2.0.0 flagged. Nothing here uses Fragment; it rides along purely
    // as basement's own dependency, so lifting it to a current release is a
    // no-op at runtime. A constraint rather than an `implementation` keeps it
    // honest: we ask for a floor without pretending the app depends on it.
    // `verifyBundledSdkFloors` below is what stops this drifting back.
    constraints {
        implementation("androidx.fragment:fragment:1.9.1") {
            because("play-services-basement pulls fragment 1.1.0, which Google Play flags as an outdated SDK")
        }
    }

    // Posters. Coil 3 splits networking out: coil-network-okhttp runs fetches
    // on the app's shared OkHttp client (KinowoApplication), and
    // coil-network-cache-control keeps Coil 2's default of honouring the CDNs'
    // Cache-Control headers (Coil 3's own default ignores them).
    implementation("io.coil-kt.coil3:coil-compose:3.6.3")
    implementation("io.coil-kt.coil3:coil-network-okhttp:3.6.3")
    implementation("io.coil-kt.coil3:coil-network-cache-control:3.6.3")

    // Backdrop blur for the floating search pill — real frosted-glass that
    // distorts the grid scrolling under it (RenderEffect on API 31+, plain
    // see-through glass below). `haze` holds the source/state; the blur effect
    // itself (`hazeBlur`) lives in `haze-blur` since Haze 2.0.
    implementation("dev.chrisbanes.haze:haze:2.2.0")
    implementation("dev.chrisbanes.haze:haze-blur:2.2.0")

    implementation("com.squareup.okhttp3:okhttp:5.5.1")
    implementation("org.jetbrains.kotlinx:kotlinx-serialization-json:1.13.0")
    implementation("org.jetbrains.kotlinx:kotlinx-coroutines-android:1.11.0")

    implementation("androidx.datastore:datastore-preferences:1.3.0")
    // Installs the bundled Baseline Profile on sideloaded / non-Play installs
    // (Play does it itself) and lets Macrobenchmark install it for measuring.
    implementation("androidx.profileinstaller:profileinstaller:1.4.1")

    testImplementation("junit:junit:4.13.2")
    testImplementation("org.jetbrains.kotlinx:kotlinx-coroutines-test:1.11.0")
    // Records the request path KinowoApi builds, so the city-slug prefix is
    // asserted without a live server.
    testImplementation("com.squareup.okhttp3:mockwebserver:5.5.1")

    // JVM (off-device) Compose UI tests via Robolectric — renders the real
    // composables and measures layout bounds without an emulator, so the
    // "two showtime chips fit one row" guarantee runs in CI. ui-test-manifest
    // (already a debugImplementation) supplies the ComponentActivity that
    // createComposeRule launches.
    testImplementation(composeBom)
    testImplementation("org.robolectric:robolectric:4.18.1")
    // The SDK 34 runtime every Robolectric test loads (@Config(sdk = [34])), at the
    // instrumentation level robolectric 4.17 expects: bump the two together.
    robolectricAndroidAll("org.robolectric:android-all-instrumented:14-robolectric-10818077-i7")
    testImplementation("androidx.compose.ui:ui-test-junit4")
    // ApplicationProvider for the DataStore round-trip test (off-device).
    testImplementation("androidx.test:core-ktx:1.7.0")

    androidTestImplementation("androidx.test.ext:junit:1.3.0")
    androidTestImplementation("androidx.test.espresso:espresso-core:3.7.0")
    androidTestImplementation("androidx.compose.ui:ui-test-junit4")
    debugImplementation("androidx.compose.ui:ui-tooling")
    debugImplementation("androidx.compose.ui:ui-test-manifest")
}

// Google Play flags an app whose BUNDLED SDKs are outdated, so the versions
// that matter are the resolved ones, not the declared ones. Renovate never
// sees these: it bumps declared dependencies only, and every module below
// arrives transitively — which is exactly how androidx.fragment sat at 1.1.0
// until Play complained about release 2.0.0.
//
// Each entry is held up by a matching `constraints` entry in `dependencies`.
// Drop an entry once upstream ships a POM that clears the floor on its own.
val sdkVersionFloors = mapOf(
    "androidx.fragment:fragment" to "1.9.0",
)

abstract class VerifyBundledSdkFloors : DefaultTask() {
    /** The release runtime classpath as `group:name` -> resolved version. */
    @get:Input abstract val resolvedModules: MapProperty<String, String>

    /** `group:name` -> the lowest version Google Play accepts. */
    @get:Input abstract val floors: MapProperty<String, String>

    @TaskAction
    fun verify() {
        val resolved = resolvedModules.get()
        val violations = floors.get().toSortedMap().mapNotNull { (module, floor) ->
            val actual = resolved[module]
            when {
                actual == null ->
                    "$module is no longer on the release runtime classpath — drop its floor, or restore the constraint that puts it there"
                !isAtLeast(actual, floor) ->
                    "$module resolved to $actual, below the $floor floor (Google Play flags it as an outdated SDK)"
                else -> null
            }
        }
        if (violations.isNotEmpty()) {
            throw GradleException(
                violations.joinToString("\n", prefix = "Bundled SDK version floors violated:\n") { "  - $it" }
            )
        }
    }

    private fun isAtLeast(actual: String, floor: String): Boolean {
        fun numbers(version: String) =
            version.substringBefore('-').split('.').map { it.toIntOrNull() ?: 0 }

        val actualNumbers = numbers(actual)
        val floorNumbers = numbers(floor)
        for (i in 0 until maxOf(actualNumbers.size, floorNumbers.size)) {
            val left = actualNumbers.getOrElse(i) { 0 }
            val right = floorNumbers.getOrElse(i) { 0 }
            if (left != right) return left > right
        }
        // Same release numbers: a pre-release qualifier (1.9.0-alpha01) sits
        // BELOW the release it leads up to.
        return !actual.contains('-') || floor.contains('-')
    }
}

val verifyBundledSdkFloors = tasks.register<VerifyBundledSdkFloors>("verifyBundledSdkFloors") {
    group = "verification"
    description = "Fails if an SDK bundled into the release build resolves below the floor Google Play requires."
    floors.set(sdkVersionFloors)
}

// The variant API rather than `configurations.named(...)`: AGP creates
// `releaseRuntimeClasspath` well after this script is evaluated, so looking it
// up by name here fails outright.
androidComponents {
    onVariants(selector().withBuildType("release")) { variant ->
        verifyBundledSdkFloors.configure {
            resolvedModules.set(
                variant.runtimeConfiguration.incoming.resolutionResult.rootComponent.map { root ->
                    val modules = mutableMapOf<String, String>()
                    val visited = mutableSetOf<ComponentIdentifier>()
                    val queue = ArrayDeque(listOf(root))
                    while (queue.isNotEmpty()) {
                        val component = queue.removeFirst()
                        if (!visited.add(component.id)) continue
                        component.moduleVersion?.let { modules["${it.group}:${it.name}"] = it.version }
                        component.dependencies
                            .filterIsInstance<ResolvedDependencyResult>()
                            .forEach { queue.addLast(it.selected) }
                    }
                    modules
                }
            )
        }
    }
}

// Gate the artifacts Play actually scans, and the standard verification
// lifecycle. `check` alone would not do: CI builds the AAB without it.
tasks.matching { it.name in setOf("check", "assembleRelease", "bundleRelease") }
    .configureEach { dependsOn(verifyBundledSdkFloors) }

apply(from = "emulator-tasks.gradle.kts")
apply(from = "device-tasks.gradle.kts")
apply(from = "test-tasks.gradle.kts")
