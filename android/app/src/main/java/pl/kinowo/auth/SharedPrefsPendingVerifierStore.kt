package pl.kinowo.auth

import android.content.Context

/** [PendingVerifierStore] in the app's private preferences: it survives the process the browser outlives. */
class SharedPrefsPendingVerifierStore(context: Context) : PendingVerifierStore {
    private val prefs = context.getSharedPreferences("kinowo_auth", Context.MODE_PRIVATE)

    override fun put(verifier: String) {
        prefs.edit().putString(KEY, verifier).apply()
    }

    override fun take(): String? = prefs.getString(KEY, null).also { prefs.edit().remove(KEY).apply() }

    private companion object {
        const val KEY = "pendingVerifier"
    }
}
