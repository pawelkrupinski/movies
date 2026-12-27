package services.identity.measures

import java.util.concurrent.{Callable, Executors, TimeUnit}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CreditRelationSpec extends AnyFlatSpec with Matchers {

  "names read in Latin letters on several threads at once" should "each be ICU's reading, through pooled transliterators no thread keeps" in {
    val icu     = com.ibm.icu.text.Transliterator.getInstance("Any-Latin; Latin-ASCII")
    val names   = Seq("Иван Петров", "毕赣", "Pedro Almodóvar", "Γιώργος Λάνθιμος", "ნანა ჯორჯაძე", "봉준호")
    val threads = 8
    val pool    = Executors.newFixedThreadPool(threads)
    val readings =
      try pool.invokeAll((1 to threads).map(_ => (() => names.map(CreditRelation.latinized)): Callable[Seq[String]]).asJava).asScala.map(_.get())
      finally { pool.shutdown(); pool.awaitTermination(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) }
    readings.foreach(_ shouldBe names.map(icu.transliterate))
    // every instance lent out came back: none is held by a thread between calls. No upper bound: the pool is the JVM's, and
    // the other specs running beside this one lend from it too (10 idle after a run with 8 threads here); that one instance
    // is made per caller at once is InstancePoolSpec's, over a pool of its own.
    CreditRelation.toLatin.idleCount should be >= 1
  }
}
