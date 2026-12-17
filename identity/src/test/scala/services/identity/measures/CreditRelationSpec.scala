package services.identity.measures

import java.util.concurrent.{Callable, Executors, TimeUnit}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class CreditRelationSpec extends AnyFlatSpec with Matchers {

  "names read in Latin letters on several threads at once" should "each be ICU's reading, through pooled transliterators no thread keeps" in {
    val icu     = com.ibm.icu.text.Transliterator.getInstance("Any-Latin; Latin-ASCII")
    val names   = Seq("Иван Петров", "毕赣", "Pedro Almodóvar", "Γιώργος Λάνθιμος", "ნანა ჯორჯაძე", "봉준호")
    val threads = 8
    val pool    = Executors.newFixedThreadPool(threads)
    val readings =
      try pool.invokeAll((1 to threads).map(_ => (() => names.map(CreditRelation.latinized)): Callable[Seq[String]]).asJava).asScala.map(_.get())
      finally { pool.shutdown(); pool.awaitTermination(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) }
    thePoint {
      readings.foreach(_ shouldBe names.map(icu.transliterate))
      // every instance lent out came back: none is held by a thread between calls, at most one was made per caller at once
      CreditRelation.toLatin.idleCount should (be >= 1 and be <= threads)
    }
  }
}
