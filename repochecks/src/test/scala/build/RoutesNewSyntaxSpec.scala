package build

import kinowo.build.RoutesNewSyntax
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** The generated routes under `-source:future` (`project/RoutesNewSyntax.scala`): Play writes `if(c) a else b`, which the flag refuses. */
class RoutesNewSyntaxSpec extends AnyFlatSpec with Matchers {

  "the routes rewrite" should "add `then` after an if's condition, its parentheses matched around strings and calls" in {
    RoutesNewSyntax.thenAdded("""this.prefix + (if(this.prefix.endsWith("/")) "" else "/") + "a"""") shouldBe
      """this.prefix + (if(this.prefix.endsWith("/")) then "" else "/") + "a""""
    RoutesNewSyntax.thenAdded("""List(if(title == ")") None else Some(x), if(n == 20) None else Some(n))""") shouldBe
      """List(if(title == ")") then None else Some(x), if(n == 20) then None else Some(n))"""
    RoutesNewSyntax.thenAdded("if(a == f(b)) 1 else 2") shouldBe "if(a == f(b)) then 1 else 2"
    RoutesNewSyntax.thenAdded("if(if(a) b else c) 1 else 2") shouldBe "if(if(a) then b else c) then 1 else 2"
    RoutesNewSyntax.thenAdded("    if (this.prefix.endsWith(\"/\")) \"\" else \"/\"") shouldBe "    if (this.prefix.endsWith(\"/\")) then \"\" else \"/\""
  }

  it should "write a wildcard import as `*`, only at the start of an import line" in {
    RoutesNewSyntax.rewritten("import play.core.routing._\nimport play.api.mvc._\nval x = a._") shouldBe
      "import play.core.routing.*\nimport play.api.mvc.*\nval x = a._"
  }

  it should "write the reverse router's implicit context as a given of its type" in {
    RoutesNewSyntax.rewritten("implicit lazy val _rrc = new play.core.routing.ReverseRouteContext(Map((\"path\", \"/public\"))); _rrc") shouldBe
      "given _rrc: play.core.routing.ReverseRouteContext = new play.core.routing.ReverseRouteContext(Map((\"path\", \"/public\"))); _rrc"
  }

  it should "leave strings, identifiers ending in if and an already converted if alone, and be idempotent" in {
    val untouched = "val s = \"if(x) y\"; val raw = \"\"\"if(x) y\"\"\"; val notif(a) = 1; elif(b)"
    RoutesNewSyntax.thenAdded(untouched) shouldBe untouched
    val once = RoutesNewSyntax.thenAdded("if(a) 1 else 2")
    thePoint {
      RoutesNewSyntax.thenAdded(once) shouldBe once
    }
  }
}
