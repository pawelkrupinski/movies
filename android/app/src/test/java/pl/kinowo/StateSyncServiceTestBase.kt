package pl.kinowo

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.test.TestScope
import kotlinx.coroutines.test.advanceUntilIdle
import org.junit.Before
import pl.kinowo.auth.StateSyncService
import pl.kinowo.auth.UserProfile

/**
 * The fixture every `StateSyncService*Test` shares: in-memory prefs, the fake
 * per-country and language clients, and the sign-in flow the service watches.
 */
@OptIn(ExperimentalCoroutinesApi::class)
abstract class StateSyncServiceTestBase {

    internal lateinit var prefs: FakeSyncPrefs
    internal lateinit var client: FakeHiddenFilmsClient
    internal lateinit var languageClient: FakeLanguageClient
    internal lateinit var userFlow: MutableStateFlow<UserProfile?>

    @Before
    fun setUp() {
        prefs = FakeSyncPrefs()
        client = FakeHiddenFilmsClient()
        languageClient = FakeLanguageClient()
        userFlow = MutableStateFlow(null)
    }

    protected fun TestScope.startService(): StateSyncService =
        StateSyncService(prefs, userFlow, client, languageClient, backgroundScope).also { it.start() }

    protected fun login() {
        userFlow.value = UserProfile(displayName = "Test", email = "test@test.com", provider = "google")
    }

    /** Starts the service and signs in with the account already holding [accountLanguage]. */
    protected fun TestScope.signInHoldingAccountLanguage(accountLanguage: String): StateSyncService {
        languageClient.remote = accountLanguage
        val service = startService()
        login()
        advanceUntilIdle()
        return service
    }

    /** Makes every language push wait on the returned gate before it answers. */
    protected fun holdLanguagePushResponses(): CompletableDeferred<Unit> {
        val gate = CompletableDeferred<Unit>()
        languageClient.beforePushResponse = { gate.await() }
        return gate
    }
}
