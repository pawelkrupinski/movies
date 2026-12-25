package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class ObjectGraphSpec extends AnyFlatSpec with Matchers {

  private final class Target
  private final class Holder(val target: Target)
  private final class Link(val next: AnyRef)
  private final class Root(val first: AnyRef, val second: AnyRef)

  // One holder reached two ways: two hops from the root, and at the end of a chain that puts it
  // exactly at the walk's depth cap (60), its target one past it. Whichever way the walk reaches
  // the holder first is where it is marked seen.
  private def rootWith(holder: Holder, shortFirst: Boolean): Root = {
    val chain = (1 to 59).foldLeft[AnyRef](holder)((next, _) => new Link(next))
    val short = new Link(holder)
    if (shortFirst) new Root(short, chain) else new Root(chain, short)
  }

  "a value two hops from the root" should "be found even when a path as long as the depth cap also leads to it" in {
    for (shortFirst <- Seq(true, false)) {
      val target = new Target
      val found  = ObjectGraph.collect(rootWith(new Holder(target), shortFirst)) { case t: Target => t }
      withClue(s"short path declared ${if (shortFirst) "first" else "second"}: ") {
        found.map(_._2) shouldBe Seq(target)
        found.head._1 shouldBe s"Root.${if (shortFirst) "first" else "second"}.next.target"
      }
    }
  }

  private final class Lazy {
    lazy val unread: Holder = new Holder(new Target)
    lazy val broken: Holder = throw new IllegalStateException("no network here")
  }

  "a value only a lazy val builds" should "be found once the root's lazy members are forced, and a throwing one named" in {
    val root = new Lazy
    ObjectGraph.collect(root) { case t: Target => t } shouldBe empty   // unforced: its field is null
    val failed = ObjectGraph.forceLazyMembers(root)
    failed.map(_._1) shouldBe Seq("broken")
    failed.head._2.getMessage shouldBe "no network here"
    ObjectGraph.collect(root) { case t: Target => t }.map(_._1) shouldBe Seq("Lazy.unread$lzy1.target")
  }

  "the walker" should "keep no state of its own between walks" in {
    ObjectGraph.collect(new Holder(new Target)) { case t: Target => t } should have size 1
    ObjectGraph.getClass.getDeclaredFields.toSeq
      .filter(f => classOf[scala.collection.mutable.Iterable[?]].isAssignableFrom(f.getType)).map(_.getName) shouldBe empty
  }

  private final class Unwalkable extends java.util.AbstractCollection[AnyRef] {
    def iterator(): java.util.Iterator[AnyRef] = throw new java.util.ConcurrentModificationException("changed under the walk")
    def size(): Int = 1
  }

  "a collection that throws while walked" should "be said at WARN, naming its path, not silently left out" in {
    val events = LogCapture.thisThread(ObjectGraph.getClass.getName.stripSuffix("$")) {
      val _ = ObjectGraph.collect(new Holder2(new Unwalkable)) { case t: Target => t } // only what the walk logs
    }
    thePoint {
      events.filter(_.getLevel == ch.qos.logback.classic.Level.WARN).map(_.getFormattedMessage)
        .exists(m => m.contains("Holder2.items") && m.contains("ConcurrentModificationException")) shouldBe true
    }
  }

  private final class Holder2(val items: AnyRef)
}
