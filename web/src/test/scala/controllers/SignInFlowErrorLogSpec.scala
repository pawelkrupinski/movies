package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Results
import ratchets.testsupport.ThePoint.thePoint
import services.auth.{OauthAccounts, OauthProfile}
import services.users.InMemoryUserRepository

/** A sign-in that fails is answered with the caller's `failed` page and logged at ERROR with its provider: the line
 *  infra's WebErrorLogRate counts, which tells someone a provider's exchange or the account store is broken. */
class SignInFlowErrorLogSpec extends AnyFlatSpec with Matchers {
  "a sign-in whose profile names no email" should "answer the failed page and log the provider at ERROR" in {
    var answered: play.api.mvc.Result = Results.Ok
    val lines = _root_.tools.LogCapture.errorsThisThread(SignInFlow.getClass.getName.stripSuffix("$")) {
      answered = SignInFlow.signIn(new OauthAccounts(new InMemoryUserRepository), "google", OauthProfile("sub-1", None, None, None),
        java.time.Instant.EPOCH, Results.Unauthorized)(_ => Results.Ok)
    }
    thePoint {
      (answered.header.status, lines.map(_.takeWhile(_ != ':'))) shouldBe (401, Seq("Sign-in through google failed"))
    }
  }
}
