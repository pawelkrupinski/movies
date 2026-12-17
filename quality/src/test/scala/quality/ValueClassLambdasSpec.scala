package quality

import java.nio.file.{Files, Path, Paths}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import quality.valueclassshapes.ValueClassShapes

/** The value-class lambdas (quality.ValueClassLambdas) against the compiler: ValueClassShapes holds each shape as code that
 *  runs. The crashing ones must throw ClassCastException (else the premise is gone: retire the measure), the working ones
 *  must not, and the measure must flag exactly the lines the shapes file marks `// crash`. The rest are text cases the
 *  shapes file cannot hold. */
class ValueClassLambdasSpec extends AnyFlatSpec with Matchers {

  private val Size: String => Int = _.length
  private val Add: (BigDecimal, BigDecimal) => BigDecimal = _ + _

  /** One value class (field `value`), one opaque type and one function-type alias, declared in another source. */
  private val Declared =
    """package a
      |final case class Weight(value: String) extends AnyVal
      |opaque type Code = String
      |object Aliases { type Show = String => Int }""".stripMargin

  private def tree(path: String, text: String) = path -> MethodMeasures.parse(path, text).fold(fail(_), identity)
  private def found(source: String): Seq[Int] =
    ValueClassLambdas.of(Seq(tree("Example.scala", source), tree("Declared.scala", Declared))).getOrElse("Example.scala", Nil).map(_.line)

  /** A repository path, from the module's directory or the repository's (where the test runs). */
  private def repository(relative: String): Path =
    Seq(Paths.get(relative), Paths.get("..", relative)).find(Files.exists(_)).getOrElse(fail(s"no $relative"))

  "the crashing shapes" should "each throw ClassCastException on the compiler that builds movies" in {
    val shapes = ValueClassShapes.crashing(Size, Add, Size)
    shapes.size should be > 10
    shapes.foreach { case (name, run) => withClue(name)(a[ClassCastException] should be thrownBy run()) }
  }

  "the working shapes" should "each run" in {
    val shapes = ValueClassShapes.working(Size, Add)
    shapes.size should be > 5
    shapes.foreach { case (name, run) => withClue(name)(noException should be thrownBy run()) }
  }

  "the measure over the shapes file" should "flag exactly the lines it marks `// crash`, and never read that file itself" in {
    val text = Files.readString(repository(ValueClassLambdas.ShapesPath))
    val marked = text.linesIterator.zipWithIndex.collect { case (line, i) if line.endsWith("// crash") => i + 1 }.toSeq
    marked.size should be > 10
    ValueClassLambdas.of(Seq(tree("Shapes.scala", text))).getOrElse("Shapes.scala", Nil).map(_.line) shouldBe marked
    ValueClassLambdas.of(Seq(tree(ValueClassLambdas.ShapesPath, text))) shouldBe empty
  }

  "a name that is no function value" should "not count: a method, a member val, a lambda's own parameter shadowing one" in {
    found("object E { def f(s: String) = s.length; def g(ws: List[a.Weight]) = ws.map(w => f(w.value)) }") shouldBe empty
    found("object E { val f: String => Int = _.length; def g(ws: List[a.Weight]) = ws.map(w => f(w.value)) }") shouldBe empty
    found("object E { def g(ws: List[a.Weight], f: String => Int) = ws.map(f => f(f.value)) }") shouldBe empty
  }

  "a function value" should "count as a parameter, a local val, an alias declared elsewhere" in {
    found("object E { def g(ws: List[a.Weight], f: String => Int) =\n ws.map(w => f(w.value)) }") shouldBe Seq(2)
    found("object E { def g(ws: List[a.Weight]) = { val f: String => Int = _.length; ws.map(w => f(w.value)) } }") shouldBe Seq(1)
    found("object E { def g(ws: List[a.Weight], f: Show) = ws.map(w => f(w.value)) }") shouldBe Seq(1)
  }

  "a field no value class declares, or a parameter typed with an opaque type (or by its val's type)" should "not count" in {
    found("object E { def g(ws: List[a.Weight], f: String => Int) = ws.map(w => f(w.name)) }") shouldBe empty
    found("object E { def g(cs: List[a.Code], f: String => Int) = cs.map((c: Code) => f(c.value)) }") shouldBe empty
    found("object E { def g(f: String => Int) = { val h: Code => Int = c => f(c.value); h } }") shouldBe empty
    found("object E { def g(f: String => Int) = { val h: a.Weight => Int = w => f(w.value); h } }") shouldBe Seq(1)
  }

  "the rows" should "hold the kind at 0, one row a source with a finding" in {
    val rows = ValueClassLambdas.rows(Map("a.scala" -> Seq(Safety.Finding(3, "w => f(w.value)"))))
    rows shouldBe Seq("limit\tvalue-class-lambda\t0", "value-class-lambda\ta.scala\t1")
  }
}
