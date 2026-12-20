package ratchets.quality

import scala.meta.*
import scala.meta.transversers.XtensionCollectionLikeUI

/** THE JSON CURSOR WALKS (core standards lane J1, 2026-12-13; Paweł: "don't use raw json parsing like that whenever
  * possible, try to map the content to case class using circe mechanisms"): a hand-written walk of circe's cursor
  * instead of a decoder derived for a case class. Read from a source's scalameta tree, per source, one finding for
  * each:
  *
  *   - a selection named `hcursor` (`json.hcursor`);
  *   - a call or selection named `downField`, `downFields`, `downArray` or `downN` (`c.downField("x")`, also infix);
  *   - a type reference `HCursor` or `ACursor` (a parameter, a typed val, an `override def apply(c: HCursor)`), written
  *     plain or qualified.
  *
  * NOT counted: an import of `HCursor` or `ACursor` alone, comments and strings (the tree holds neither), `.as[T]`,
  * `decode[T]`, derived decoders, `Decoder.forProduct1`, `emap`, `mapObject`, `JsonObject.add`, and a `.get` on
  * anything (without types a cursor's `get` cannot be told from any other). Each has a test pair in JsonCursorsTest.
  */
object JsonCursors {

  private val Navigations = Set("downField", "downFields", "downArray", "downN")
  private val CursorTypes = Set("HCursor", "ACursor")
  private val Entry = "hcursor"

  /** Every cursor walk a source makes, in source order. */
  def of(tree: Tree): Seq[Safety.Finding] =
    tree
      .collect {
        case s: Term.Select if s.name.value == Entry || Navigations(s.name.value) =>
          Safety.Finding(s.name.pos.startLine + 1, s.name.value)
        case i: Term.ApplyInfix if Navigations(i.op.value) => Safety.Finding(i.op.pos.startLine + 1, i.op.value)
        case t: Type.Name if CursorTypes(t.value)          => Safety.Finding(t.pos.startLine + 1, t.value)
      }
      .sortBy(_.line)

  /** The `json-cursor` rows: limit 0, and a source's count. */
  def rows(jsonCursors: Map[String, Seq[Safety.Finding]]): Seq[String] =
    "limit\tjson-cursor\t0" +: jsonCursors.toSeq.filter(_._2.nonEmpty).sortBy(_._1).map { (path, found) =>
      s"json-cursor\t$path\t${found.size}"
    }

  /** One line an instance: why its row counts (bin/ratchet-explain). */
  def explained(jsonCursors: Map[String, Seq[Safety.Finding]]): Seq[String] =
    jsonCursors.toSeq
      .sortBy(_._1)
      .flatMap((path, found) => found.map(f => s"json-cursor\t$path\tfinding\t$path:${f.line}\t${f.what}"))
}
