package pl.kinowo.deeplink

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test

class AuthCallbackTest {
    @Test
    fun theCodeOfAnAuthDoneCallback() {
        assertEquals("abc123", AuthCallback.codeOf("kinowo://auth-done?code=abc123"))
        assertEquals("a b+c", AuthCallback.codeOf("kinowo://auth-done?x=1&code=a%20b%2Bc"))
    }

    @Test
    fun anyOtherLinkHasNoCode() {
        assertNull(AuthCallback.codeOf("kinowo://auth-done"))
        assertNull(AuthCallback.codeOf("kinowo://auth-done?other=1"))
        assertNull(AuthCallback.codeOf("kinowo://poznan/?code=abc"))
        assertNull(AuthCallback.codeOf("https://kinowo.net/auth-done?code=abc"))
        assertNull(AuthCallback.codeOf("not a uri ::"))
        assertNull(AuthCallback.codeOf(null))
    }
}
