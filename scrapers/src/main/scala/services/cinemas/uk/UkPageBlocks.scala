package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.Element

/** The repeated blocks a UK venue's own page prints its programme in: a card, a row, a day's section. */
private[uk] object UkPageBlocks {

  /** The blocks `selector` finds, their links resolved on `site`. A page with none is one the parser no longer reads, not an
   *  empty programme, and fails the scrape saying what is `missing`. */
  def in(html: String, site: String, selector: String, missing: String): Seq[Element] = {
    val blocks = Jsoup.parse(html, site + "/").select(selector).asScala.toSeq
    require(blocks.nonEmpty, s"$missing: the site changed")
    blocks
  }
}
