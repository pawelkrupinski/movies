package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.tasks.WorkerId

/** The typed ids (CLAUDE.md, "Typed ids, not strings"): opaque types, each its raw value at run time -- what a log line, a
 *  URL, a Twirl template and a codec see. That none compares equal to a raw String (`CanEqual`) the compiler holds wherever
 *  one is compared; a compile-time check here (`assertTypeError`) is left out: in one compile run with the other specs it
 *  broke their implicit conversions (a clean `common/Test/compile` failed in 6 unrelated specs, 2026-12-09). */
class TypedIdsSpec extends AnyFlatSpec with Matchers {

  "a film id" should "be its raw value at run time" in {
    FilmId("f0123").toString shouldBe "f0123"
    Map(FilmId("f1") -> 1).get(FilmId("f1")) shouldBe Some(1)
  }

  it should "survive a lambda that only unwraps it (a value class was eta-reduced into a String function, and threw)" in {
    val length: String => Int = _.length
    val ofFilm: FilmId => Int = id => length(id.value)
    ofFilm(FilmId("abc")) shouldBe 3
  }

  "a worker id" should "render as its raw value, and name a process's worker threads after it" in {
    WorkerId("pod-a-3").toString shouldBe "pod-a-3"
    WorkerId("pod-a").thread(3) shouldBe WorkerId("pod-a-3")
  }

  "a settings value" should "be its raw value at run time and survive an unwrapping lambda (a value class threw there)" in {
    settings.TmdbApiKey("k").toString shouldBe "k"
    settings.WorkerPoolSize(4).toString shouldBe "4"
    val length: String => Int = _.length
    val ofKey: settings.TmdbApiKey => Int = key => length(key.value)
    ofKey(settings.TmdbApiKey("abc")) shouldBe 3
  }

  "a harness value and a proxy credential" should "be their raw value at run time too" in {
    settings.SpecTimeScale(3).toString shouldBe "3"
    tools.ProxyUser("u").toString shouldBe "u"
  }
}
