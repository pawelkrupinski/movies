package controllers

import models.UserId

import models.User
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Result

import java.time.Instant
import scala.util.{Failure, Success}

/** [[AdminGate]]'s admission over lookup outcomes, with no request or user store. */
class AdminGateSpec extends AnyFlatSpec with Matchers {

  private def user(email: Option[String]) = User(UserId("u"), "google", "s", email, None, None, Instant.EPOCH, Instant.EPOCH)
  private val allow = Set("admin@example.com")

  private def denied(admission: AdminGate.Admission): Result = admission match {
    case AdminGate.Admission.Denied(result) => result
    case other                              => fail(s"expected a denial, got $other")
  }

  "AdminGate.admission" should "admit an allowlisted email" in {
    AdminGate.admission(Success(Some(user(Some("admin@example.com")))), allow) shouldBe Success(AdminGate.Admission.Admitted)
  }

  it should "answer 401 for nobody signed in" in {
    denied(AdminGate.admission(Success(None), allow).get).header.status shouldBe 401
  }

  it should "answer 403 for a user off the allowlist or with no email" in {
    denied(AdminGate.admission(Success(Some(user(Some("x@example.com")))), allow).get).header.status shouldBe 403
    denied(AdminGate.admission(Success(Some(user(None))), allow).get).header.status shouldBe 403
  }

  it should "answer 503 for a user row that could not be read" in {
    val failed = Failure(SignedInUser.LookupFailed(new RuntimeException("down")))
    denied(AdminGate.admission(failed, allow).get).header.status shouldBe 503
  }

  it should "keep any other failure a failure" in {
    val boom = new IllegalStateException("boom")
    AdminGate.admission(Failure(boom), allow) shouldBe Failure(boom)
  }
}
