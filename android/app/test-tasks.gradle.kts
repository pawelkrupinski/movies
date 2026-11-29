// Applied by build.gradle.kts (`apply(from = "test-tasks.gradle.kts")`): how the unit-test
// tasks run. `robolectricAndroidAll` is the configuration build.gradle.kts declares.

// BaselineProfileTest reads that file from disk: declare it, so regenerating
// (or losing) the profile reruns the unit tests instead of leaving them up to date.
tasks.withType<Test>().configureEach {
    inputs.files("src/main/generated/baselineProfiles/baseline-prof.txt").withPropertyName("baselineProfile")
}

// ROBOLECTRIC'S ANDROID RUNTIME THROUGH GRADLE. Left to itself, Robolectric downloads the
// ~150 MB android-all jar from Maven Central at test time, into ~/.m2, which no CI cache
// keeps: every CI run fetched it again, and on 2026-11-07 Maven Central answered 429 and
// 68 Robolectric classes failed (Android #430, Order independence #51). Gradle resolves
// it instead, from its dependency cache (kept by setup-gradle, with Gradle's own retries),
// and the tests run Robolectric offline over that copy: a missing jar fails, never fetches.
val robolectricAndroidAllDir = layout.buildDirectory.dir("robolectric-android-all")
val syncRobolectricAndroidAll = tasks.register<Sync>("syncRobolectricAndroidAll") {
    from(configurations.getByName("robolectricAndroidAll"))
    into(robolectricAndroidAllDir)
}
tasks.withType<Test>().configureEach {
    dependsOn(syncRobolectricAndroidAll)
    systemProperty("robolectric.offline", "true")
    systemProperty("robolectric.dependency.dir", robolectricAndroidAllDir.get().asFile.absolutePath)
}

// PlayListingTest reads `src/main/play/` off the filesystem rather than from the
// classpath, so Gradle has no way to know those files are test inputs: editing a
// listing or a contact field left `testDebugUnitTest` UP-TO-DATE and the guard
// never ran. Declaring the directory makes a store-metadata edit re-run the test
// that guards it.
tasks.withType<Test>().configureEach {
    inputs.dir(layout.projectDirectory.dir("src/main/play"))
        .withPropertyName("playStoreMetadata")
        .withPathSensitivity(PathSensitivity.RELATIVE)

    // ORDER INDEPENDENCE (the nightly order-independence workflow). With
    // `-PtestOrderSeed=<n>` the run is ShuffledOrderSuite alone — every unit test, classes
    // and methods reordered by the seed, in one JVM as usual. Without it that suite is
    // excluded, so an ordinary run executes each test exactly once, in Gradle's order.
    // How many seeded sequences StateSyncModelTest runs (`-PsyncModelSeeds=<n>`;
    // the nightly run sets thousands). The same knob as iOS `SYNC_MODEL_SEEDS`.
    providers.gradleProperty("syncModelSeeds").orNull?.let { systemProperty("kinowo.syncModelSeeds", it) }

    val testOrderSeed = providers.gradleProperty("testOrderSeed").orNull
    if (testOrderSeed == null) {
        exclude("**/ShuffledOrderSuite*")
    } else {
        systemProperty("kinowo.testOrderSeed", testOrderSeed)
        filter.includeTestsMatching("pl.kinowo.order.ShuffledOrderSuite")
        outputs.upToDateWhen { false }
    }
}
