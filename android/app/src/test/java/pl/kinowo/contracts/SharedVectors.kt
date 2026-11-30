package pl.kinowo.contracts

import kotlinx.serialization.KSerializer
import kotlinx.serialization.json.Json
import java.io.File

/** A checked-in vector file of `test/resources/`, which iOS and the web read too: the platforms
 *  hold their display logic to the same cases (the display-logic-on-all-clients rule). */
object SharedVectors {
    private val json = Json { ignoreUnknownKeys = true }

    /** Gradle runs unit tests from the module dir (`android/app`); walk up to the repo root. */
    fun <T> load(name: String, serializer: KSerializer<T>): T {
        val start = File(System.getProperty("user.dir") ?: ".").absoluteFile
        val file = generateSequence(start) { it.parentFile }
            .map { it.resolve("test/resources/$name") }
            .firstOrNull { it.isFile }
            ?: error("test/resources/$name not found above $start")
        return json.decodeFromString(serializer, file.readText())
    }
}
