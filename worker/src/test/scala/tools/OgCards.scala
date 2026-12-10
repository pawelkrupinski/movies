package tools

import java.awt.image.BufferedImage

/** The film card drawn whole, as the specs draw it: [[OgCardRenderer]]'s base with its badges in their slot, and encoded
 *  for serving. Production draws the two layers apart (`ShareCardDrawing`, a base kept and reused across rating
 *  changes); a spec of what the card looks like draws it at once. */
object OgCards {
  /** The card encoded for serving: [[renderImage]], JPEG. */
  def render(title: String, subtitle: String, badges: Seq[OgCardRenderer.Badge], poster: Option[BufferedImage],
             host: String, directorLine: Option[String] = None, synopsis: Option[String] = None): Array[Byte] =
    OgCardRenderer.encodeCard(renderImage(title, subtitle, badges, poster, host, directorLine, synopsis))

  /** The film card as a raster, before it is encoded — its base ([[OgCardRenderer.renderBase]]) with the badges
   *  drawn into their slot ([[OgCardRenderer.withBadges]]). Separate from [[render]] so what the card LOOKS like
   *  and what it is ENCODED as are two questions with two answers: the specs that sample pixels
   *  assert on this, and only the format test goes through the lossy encoder. */
  def renderImage(title: String, subtitle: String, badges: Seq[OgCardRenderer.Badge], poster: Option[BufferedImage],
                  host: String, directorLine: Option[String] = None, synopsis: Option[String] = None): BufferedImage =
    OgCardRenderer.withBadges(OgCardRenderer.renderBase(title, subtitle, poster, host, directorLine, synopsis),
               OgCardRenderer.badgeSlot(title, subtitle, OgCardRenderer.layoutFor(poster)), badges)
}
