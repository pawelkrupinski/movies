pluginManagement {
    repositories {
        google {
            content {
                includeGroupByRegex("com\\.android.*")
                includeGroupByRegex("com\\.google.*")
                includeGroupByRegex("androidx.*")
            }
        }
        // Maven Central's artifacts from Google's mirror of it FIRST: Maven Central answers the shared
        // GitHub runner addresses 429 ("Too Many Requests") -- Robolectric's android-all (Android #430,
        // Order independence #51, #52), error_prone_annotations after a Renovate bump (Order
        // independence #142). Gradle tries the next repository only on a 404, never on a 429, so
        // Maven Central stays after the mirror only for what the mirror has not copied yet.
        // (android/scripts/gradle_repositories_test.py; sbt reads the same mirror.)
        maven("https://maven-central.storage-download.googleapis.com/maven2/") {
            name = "MavenCentralGoogleMirror"
        }
        mavenCentral()
        gradlePluginPortal()
    }
}
dependencyResolutionManagement {
    repositoriesMode.set(RepositoriesMode.FAIL_ON_PROJECT_REPOS)
    repositories {
        google()
        // The mirror first, as pluginManagement's (that block cannot read a value declared here).
        maven("https://maven-central.storage-download.googleapis.com/maven2/") {
            name = "MavenCentralGoogleMirror"
        }
        mavenCentral()
    }
}

rootProject.name = "Kinowo"
include(":app")
include(":baselineprofile")
