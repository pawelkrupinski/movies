package quality

import scala.meta.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The safety measures, one shape each that counts and its twin that does not (CLAUDE.md, "Errors are seen, calls are total,
 *  signatures are small", the owner, 2026-12-09). */
class SafetySpec extends AnyFlatSpec with Matchers {

  private def tree(source: String): Source = MethodMeasures.parse("Example.scala", source).fold(fail(_), identity)
  private def method(source: String, name: String): MethodMeasures.Method =
    MethodMeasures.methods(tree(source)).find(_.name == name).getOrElse(fail(s"no method $name"))
  private def swallowed(body: String): Seq[String] =
    method(s"object Example {\n  def f(): Any = {\n$body\n  }\n}", "f").swallowed.map(_.what)
  private def partial(body: String): Seq[String] = Safety.partialCalls(tree(s"object Example {\n$body\n}")).map(_.what)

  "a catch-all arm" should "count when it drops the error" in {
    swallowed("try run() catch { case _: Exception => () }") shouldBe Seq("catch arm `_: Exception` drops the error")
    swallowed("try run() catch { case NonFatal(_) => None }") should have size 1
    swallowed("try run() catch { case e: Throwable => 0 }") should have size 1
    swallowed("future.recover { case _ => default }") shouldBe Seq(".recover arm `_` drops the error")
  }

  it should "not count when it logs, counts, rethrows, carries the error or names the failure" in {
    swallowed("try run() catch { case NonFatal(e) => logger.warn(\"lost\", e); None }") shouldBe empty
    swallowed("try run() catch { case _: Exception => failures.inc(); None }") shouldBe empty
    swallowed("try run() catch { case e: Throwable => cleanUp(); throw e }") shouldBe empty
    swallowed("try run() catch { case NonFatal(e) => Left(e.getMessage) }") shouldBe empty
    swallowed("try run() catch { case NonFatal(_) => Outcome.Failed }") shouldBe empty
    swallowed("future.recover { case e => Problem(e) }") shouldBe empty
  }

  "a narrow catch arm" should "not count: the error it names is handled by policy" in {
    swallowed("try run() catch { case _: java.io.FileNotFoundException => None }") shouldBe empty
  }

  "Try(...).toOption and Try(...).getOrElse" should "count, a Try kept as a value should not" in {
    swallowed("Try(s.toInt).toOption") shouldBe Seq("Try(...).toOption")
    swallowed("scala.util.Try { read() }.getOrElse(0)") shouldBe Seq("Try(...).getOrElse")
    swallowed("Try(s.toInt).toEither") shouldBe empty
    swallowed("s.toIntOption") shouldBe empty
  }

  "a partial call" should "count: Option.get, head, last, tail, reduce, asInstanceOf, isInstanceOf, null" in {
    partial("def f(o: Option[Int], xs: Seq[Int], a: Any) = (o.get, xs.head, xs.last, xs.tail, xs.reduce(_ + _), " +
      "a.asInstanceOf[Int], a.isInstanceOf[Int], null)") shouldBe
      Seq(".get", ".head", ".last", ".tail", ".reduce", ".asInstanceOf", ".isInstanceOf", "null")
  }

  it should "not count a call with an argument list, a total holder's get or a map's get handed on as a function" in {
    partial("def f(m: Map[Int, Int], ids: Seq[Int]) = (m.get(1), javaThing.get(), ids.flatMap(m.get), xs.headOption)") shouldBe empty
    partial("def f(doc: Document) = doc.get[BsonString](\"host\")") shouldBe empty
    partial("private val state = new java.util.concurrent.atomic.AtomicReference(0)\ndef f = state.get") shouldBe empty
    partial("def f(ref: AtomicInteger) = ref.get") shouldBe empty
    partial("def f(pool: ExecutorService) = pool.submit(task).get") shouldBe empty
  }

  "a Boolean parameter" should "count on a public def and a class constructor, not on a private or override def" in {
    method("object Example { def f(force: Boolean, n: Int): Int = n }", "f").signature.booleans.map(_.what) shouldBe Seq("force: Boolean")
    method("object Example { private def f(force: Boolean): Int = 0 }", "f").signature.booleans shouldBe empty
    method("object Example { override def f(force: Boolean): Int = 0 }", "f").signature.booleans shouldBe empty
    method("object Example { def f(n: Int)(using strict: Boolean): Int = n }", "f").signature.booleans shouldBe empty
    Safety.constructors(tree("class Worker(dryRun: Boolean) { def go = if (dryRun) 0 else 1 }")).map(_.signature.booleans.size) shouldBe Seq(1)
  }

  it should "not count a case class field never read inside its own class, but count one branched on there" in {
    Safety.constructors(tree("final case class Row(id: Int, enabled: Boolean)")).map(_.signature.booleans.size) shouldBe Seq(0)
    Safety.constructors(tree("final case class Row(id: Int, on: Boolean) { def lit = copy(on = true) }")).map(_.signature.booleans.size) shouldBe Seq(0)
    Safety.constructors(tree("final case class Row(id: Int, enabled: Boolean) { def shown = if (enabled) id else 0 }"))
      .map(_.signature.booleans.size) shouldBe Seq(1)
  }

  "the parameters" should "count every explicit one of a def and a constructor, a using clause aside" in {
    method("object Example { def f(a: Int, b: Int)(c: Int)(using d: Int): Int = a }", "f").signature.parameters shouldBe 3
    Safety.constructors(tree("class C(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int) { def this() = this(1, 2, 3, 4, 5, 6, 7) }"))
      .map(_.signature.parameters) shouldBe Seq(7, 0)
  }

  it should "leave a case-class record's fields out, the data-bag rule holding them, and count a class constructor's" in {
    val eight = "(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)"
    Safety.constructors(tree(s"final case class Row$eight")).map(_.signature.parameters) shouldBe Seq(0)
    Safety.constructors(tree(s"final class Row$eight")).map(_.signature.parameters) shouldBe Seq(8)
  }

  it should "leave out a constructor whose every parameter is a collaborator, and count one with a data parameter" in {
    val collaborators = "(a: Clock, b: Repo, c: Sink, d: Option[Repo], e: Pool, f: => Repo, g: Int => Unit)"
    Safety.constructors(tree(s"final class Wired$collaborators")).map(_.signature.parameters) shouldBe Seq(0)
    Safety.constructors(tree("final class Wired(a: Clock, b: Repo, c: Sink, d: Pool, e: Seq[Repo], f: Clock, g: Repo, name: String)"))
      .map(_.signature.parameters) shouldBe Seq(8)
    val withRecord = "final class Wired(a: Clock, b: Repo, c: Sink, d: Pool, e: Clock, f: Repo, g: Country)"
    Safety.constructors(tree(withRecord)).map(_.signature.parameters) shouldBe Seq(0)
    Safety.constructors(tree(withRecord), Set("Country")).map(_.signature.parameters) shouldBe Seq(7)
    Safety.constructors(tree("class W(a: Clock) { def this(a: Clock, b: Repo) = this(a); def this(n: Int, b: Repo) = this(null) }"))
      .map(_.signature.parameters) shouldBe Seq(0, 0, 2)
    method("object Example { def f(a: Clock, b: Repo, c: Sink, d: Pool, e: Clock, f: Repo, g: Repo): Int = 1 }", "f")
      .signature.parameters shouldBe 7
  }

  it should "read an opaque alias of a primitive as data, so a constructor taking one still counts" in {
    val source = tree("object S { opaque type Knob = Int; opaque type Ids = Seq[String]; opaque type Handle = Repo }")
    Safety.dataAliases(source) shouldBe Set("Knob", "Ids")
    // one reading with coupling's typed ids (kinowo.build.TypeShapes, which CouplingSpec's typed-id test runs through Coupling)
    Seq("Int" -> true, "Seq[String]" -> true, "Option[Long]" -> true, "Repo" -> false, "Throwable => Unit" -> false, "(Int, String)" -> true, "Repo & Sink" -> false, "Int & Long" -> true, "Repo with Sink" -> false, "Repo { def x: Int }" -> false, "String { def x: Int }" -> true, "Option[Repo & Sink]" -> false)
      .foreach { case (body, data) => withClue(body)(kinowo.build.TypeShapes.isDataAlias(body, Set.empty) shouldBe data) }
    val wired = "final class W(a: Clock, b: Repo, c: Sink, d: Pool, e: Clock, f: Repo, knob: Knob)"
    Safety.constructors(tree(wired)).map(_.signature.parameters) shouldBe Seq(0)
    Safety.constructors(tree(wired), Safety.dataAliases(source)).map(_.signature.parameters) shouldBe Seq(7)
  }

  "the rows" should "key a constructor `<Owner.Class>.this` and hold every kind to its limit" in {
    val source = QualityReport.SourceFile("m/src/main/scala/C.scala",
      "object O {\n  class C(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, on: Boolean) { def x = Try(a).toOption.get }\n}")
    SafetyRows.rows(QualityReport.measureAll(Seq(source))) shouldBe Seq(
      "limit\tswallowed-error\t0", "limit\tpartial-call\t0", "limit\tboolean-parameter\t0", "limit\tparameters\t6",
      "boolean-parameter\tm/src/main/scala/C.scala:O.C.this\t1",
      "parameters\tm/src/main/scala/C.scala:O.C.this\t8",
      "partial-call\tm/src/main/scala/C.scala\t1",
      "swallowed-error\tm/src/main/scala/C.scala:O.C.x\t1")
  }
}
