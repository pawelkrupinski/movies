package tools

import scala.util.Using
import java.awt.geom.RoundRectangle2D
import java.awt.image.BufferedImage
import java.awt.{Color, Font, FontMetrics, GradientPaint, Graphics2D, RenderingHints}
import java.io.ByteArrayOutputStream
import javax.imageio.{IIOImage, ImageIO, ImageWriteParam}

/**
 * Renders the 1200×630 Open Graph "share card" for a film page — the image
 * WhatsApp / Messenger / Slack / Telegram / X embed when a `/movie` link is
 * shared.
 *
 * Why a server-rendered composite instead of just handing the raw poster to
 * `og:image`: every large-card preview (Messenger / Facebook especially)
 * crops a portrait 2:3 poster to its own ~1.91:1 frame and never surfaces the
 * rating text that lives in `og:description`. Baking the poster + title +
 * rating badges into one 1200×630 image (which is already 1.91:1) makes the
 * crop a no-op and puts the ratings *inside* the picture, so they always show.
 *
 * Pure: card data + an optional already-decoded poster in, PNG bytes out. No
 * HTTP and no Mongo — the worker fetches and decodes the poster
 * so this stays trivially unit-testable (render to a BufferedImage, sample
 * pixels).
 *
 * Fonts are bundled (DejaVu Sans, full Polish coverage) and loaded via
 * `Font.createFont`, because the prod base image (`eclipse-temurin:25-jre`)
 * ships no system fonts — a logical `SANS_SERIF` would rasterise tofu for
 * `ł ę ó ż ś ć ń ą`.
 */
object OgCardRenderer {
  val Width  = 1200
  val Height = 630

  /** The card's wire format. Named here rather than spelled at each call site so
   *  the controller's Content-Type, the `og:image:type` meta tag and the encoder
   *  cannot drift apart -- a card served as `image/png` that is really a JPEG is
   *  the kind of disagreement a preview scraper refuses rather than reports. */
  val MimeType = "image/jpeg"

  /** See [[toJpeg]] for why 0.85 and not the ImageIO default. */
  private val JpegQuality = 0.85f

  private val Margin  = 56                  // text inset from the top/right/bottom edges
  // Full-bleed poster: flush to the left/top/bottom edges (no padding), spanning
  // the whole card height, so it's as large as a 2:3 poster can be here.
  private val PosterH = Height               // 630
  private val PosterW = (Height * 2) / 3     // 420 — 2:3 at full height

  /** The box the card cover-scales a poster into (the full-bleed column). [[PosterDecode]] reads
   *  posters subsampled to the smallest size that still covers it, and the worker's poster cache
   *  stores them at exactly this size ([[coverSlot]]). */
  val PosterSlotWidth: Int  = PosterW
  val PosterSlotHeight: Int = PosterH
  private val Gutter  = 48
  private val PosterTextX = PosterW + Gutter // text column when a poster is shown

  private val Bg          = new Color(0x14, 0x17, 0x1f)
  private val BgBottom    = new Color(0x09, 0x0a, 0x0f)
  private val TitleCol    = Color.WHITE
  private val SubCol      = new Color(0x9a, 0xa3, 0xb2)
  private val SynopsisCol = new Color(0xc2, 0xca, 0xd6) // a touch brighter than SubCol so the body copy reads
  private val FooterCol   = new Color(0x70, 0x78, 0x86)

  // Cap on synopsis lines so a long plot summary fills the space below the
  // ratings without crowding the footer; the available-height calc trims it
  // further when the title wraps or there are two rows of rating pills.
  private val MaxSynopsisLines = 6

  // ── Rating badges — mirror the web `_ratingStyles` two-segment pills (a
  //    coloured brand label + a dark value segment), so a shared card looks
  //    like the on-site/iOS/Android ratings. Hex values copied verbatim. ──
  private def rgb(hex: Int) = new Color((hex >> 16) & 0xff, (hex >> 8) & 0xff, hex & 0xff)
  private val ValueBg = rgb(0x2a2a3e) // the dark value-segment background shared by IMDb/RT/FW

  /** One coloured segment of a rating badge. `bold` picks the label weight (700)
   *  vs the value weight; `padX` mirrors the web label (.3rem) vs value (.35rem)
   *  horizontal padding, scaled to the card's font. */
  case class Seg(text: String, bg: Color, fg: Color, bold: Boolean, padX: Int)

  /** A rating badge = one or two adjoining [[Seg]]s (Metacritic is value-only),
   *  drawn as a single rounded pill with a square seam between segments. */
  case class Badge(segs: Seq[Seg])

  /** Build the rating badges in the web's order (IMDb, Metacritic, RT, FW) with
   *  the exact `_ratingStyles` colours, skipping sources that aren't set. RT is
   *  red-label "fresh" (≥60%) vs green-label "rotten", matching the site. */
  def ratingBadges(imdb: Option[Double], metascore: Option[Int],
                   rottenTomatoes: Option[Int], filmweb: Option[Double]): Seq[Badge] = {
    val lp = 18 // label padX  (~.3rem at the card font)
    val vp = 22 // value padX  (~.35rem)
    Seq(
      imdb.map(r => Badge(Seq(
        Seg("IMDb", rgb(0xf5c518), Color.BLACK, bold = true, lp),
        Seg(f"$r%.1f", ValueBg, rgb(0xf5c518), bold = false, vp)))),
      metascore.map(m => Badge(Seq(
        Seg(m.toString, rgb(0x66cc66), rgb(0x002200), bold = true, vp)))),
      rottenTomatoes.map { rt =>
        val fresh = rt >= 60
        Badge(Seq(
          Seg("RT", rgb(if fresh then 0xfa320a else 0x1a8f1a), Color.WHITE, bold = true, lp),
          Seg(s"$rt%", ValueBg, rgb(if fresh then 0xff7c5a else 0x6cd06c), bold = false, vp)))
      },
      filmweb.map(r => Badge(Seq(
        Seg("FW", rgb(0xff6c00), Color.WHITE, bold = true, lp),
        Seg(f"$r%.1f", ValueBg, rgb(0xff9c4a), bold = false, vp))))
    ).flatten
  }

  /** `node` as a DOM element: the JPEG metadata tree is built of them, anything else is a changed JDK. */
  private def element(node: org.w3c.dom.Node): org.w3c.dom.Element = node match {
    case found: org.w3c.dom.Element => found
    case other                      => throw new IllegalStateException(s"JPEG metadata: expected a DOM element, found $other")
  }

  private def loadFont(resource: String): Font = {
    val is = Option(getClass.getResourceAsStream(resource))
      .getOrElse(throw new IllegalStateException(s"Bundled font not found on classpath: $resource"))
    Using.resource(is) { font =>
      try Font.createFont(Font.TRUETYPE_FONT, font)
      catch { case e: Exception => throw new IllegalStateException(s"Failed to load bundled font $resource", e) }
    }
  }

  // Loaded once; `deriveFont` is cheap and thread-safe per call.
  private[tools] val regular = loadFont("/fonts/DejaVuSans.ttf")
  private[tools] val bold    = loadFont("/fonts/DejaVuSans-Bold.ttf")

  /** Whether a card's text sits beside a poster or from the margin. */
  enum CardLayout derives CanEqual {
    case WithPoster, WithoutPoster
  }

  /** The layout a card drawn with `poster` (or none) has. */
  def layoutFor(poster: Option[?]): CardLayout = if poster.isDefined then CardLayout.WithPoster else CardLayout.WithoutPoster

  /** Where the rating badges go: left edge, top, right edge and the height reserved for them. */
  final case class BadgeSlot(x: Int, y: Int, right: Int, height: Int)

  /** The badge rows' place on a card with this title and subtitle. A pure function of the LAYOUT
   *  inputs — never of the ratings — and it always reserves room for the widest set of badges the
   *  card can carry (all four, widest values), so the director and synopsis below never move when a
   *  rating does. That is what lets a card's base be cached and reused across rating changes. */
  def badgeSlot(title: String, subtitle: String, layout: CardLayout): BadgeSlot = {
    val scratch = new BufferedImage(1, 1, BufferedImage.TYPE_INT_RGB)
    val g = scratch.createGraphics()
    try {
      applyHints(g)
      val textLeft  = if layout == CardLayout.WithPoster then PosterTextX else Margin
      val textRight = Width - Margin
      val top = titleBlockBottom(g, title, subtitle, textLeft, textRight - textLeft, draw = false) + 36
      BadgeSlot(textLeft, top, textRight, badgesHeight(g, WidestBadges, textRight - textLeft))
    } finally g.dispose()
  }

  /** The widest badges a card can show: every source, at its widest value. */
  private val WidestBadges: Seq[Badge] = ratingBadges(imdb = Some(10.0), metascore = Some(100), rottenTomatoes = Some(100), filmweb = Some(10.0))

  /** The card WITHOUT its rating badges: background, poster, title, subtitle, director, synopsis and
   *  footer, with the badge rows ([[badgeSlot]]) left as background. `subtitle` is the year · genres line;
   *  `poster` the decoded poster image, or None (a text-only card, for films with no poster). `host` is the bare
   *  domain drawn in the footer — passed in rather than hardcoded so a UK card says `showtimes.cc/uk`, which the
   *  literal it replaced did not. `directorLine` (the caller's finished "Regie: Name, Name" — label included, because
   *  this renderer has no `Messages` and a literal here printed Polish onto every country's card) and `synopsis` fill
   *  the space below the ratings — both optional, each omitted when absent. */
  def renderBase(title: String, subtitle: String, poster: Option[BufferedImage], host: String,
                 directorLine: Option[String] = None, synopsis: Option[String] = None): BufferedImage = {
    val img = new BufferedImage(Width, Height, BufferedImage.TYPE_INT_RGB)
    val g   = img.createGraphics()
    try {
      applyHints(g)

      g.setPaint(new GradientPaint(0f, 0f, Bg, 0f, Height.toFloat, BgBottom))
      g.fillRect(0, 0, Width, Height)

      val textLeft = poster match {
        case Some(p) => drawPoster(g, p); PosterTextX
        case None    => Margin
      }
      val textRight = Width - Margin
      val textW     = textRight - textLeft

      val _ = titleBlockBottom(g, title, subtitle, textLeft, textW, draw = true) // drawn: its bottom edge is only for layout
      val slot = badgeSlot(title, subtitle, layoutFor(poster))
      var yPosition = slot.y + slot.height

      val footerBaseline = Height - Margin
      // Keep the body copy just clear of the footer line (~its ascent).
      val bodyBottom = footerBaseline - 30

      directorLine.map(_.trim).filter(_.nonEmpty).foreach { d =>
        yPosition = drawDirectorLine(g, d, textLeft, textW, yPosition)
      }
      synopsis.map(_.trim).filter(_.nonEmpty).foreach { text =>
        yPosition = drawSynopsis(g, text, textLeft, textW, yPosition, bodyBottom)
      }

      g.setFont(regular.deriveFont(28f))
      g.setColor(FooterCol)
      val ffm    = g.getFontMetrics
      g.drawString(host, textRight - ffm.stringWidth(host), footerBaseline)
    } finally g.dispose()

    img
  }

  /** The director line below the badge rows, from `yPosition`; the y just below it. */
  private def drawDirectorLine(g: Graphics2D, director: String, textLeft: Int, textW: Int, yPosition: Int): Int = {
    g.setFont(regular.deriveFont(27f))
    g.setColor(SubCol)
    val dfm      = g.getFontMetrics
    val baseline = yPosition + 26 + dfm.getAscent
    g.drawString(ellipsize(g, director, textW), textLeft, baseline)
    baseline + dfm.getDescent
  }

  /** As many synopsis lines (at most [[MaxSynopsisLines]]) as fit above `bodyBottom`, from `yPosition`; the y just
   *  below them. */
  private def drawSynopsis(g: Graphics2D, text: String, textLeft: Int, textW: Int, yPosition: Int, bodyBottom: Int): Int = {
    var y = yPosition + 16
    g.setFont(regular.deriveFont(29f))
    g.setColor(SynopsisCol)
    val pfm      = g.getFontMetrics
    val lineH    = pfm.getAscent + pfm.getDescent + 6
    val fits     = math.max(0, (bodyBottom - y) / lineH)
    val maxLines = math.min(MaxSynopsisLines, fits)
    if maxLines > 0 then
      for line <- wrap(g, text, textW, maxLines) do {
        y += pfm.getAscent
        g.drawString(line, textLeft, y)
        y += pfm.getDescent + 6
      }
    y
  }

  /** `badges` drawn into `slot` on `base` (in place), which is returned. */
  def withBadges(base: BufferedImage, slot: BadgeSlot, badges: Seq[Badge]): BufferedImage = {
    val g = base.createGraphics()
    try { applyHints(g); drawBadges(g, badges, slot.x, slot.y, slot.right - slot.x) }
    finally g.dispose()
    base
  }

  /** Title (up to three lines) and subtitle from the top margin; the y just below them. Drawn, or
   *  only measured when `draw` is false. */
  private def titleBlockBottom(g: Graphics2D, title: String, subtitle: String, textLeft: Int, textW: Int, draw: Boolean): Int = {
    var yPosition = Margin + 12
    g.setFont(bold.deriveFont(60f))
    g.setColor(TitleCol)
    val titleFm = g.getFontMetrics
    for line <- wrap(g, title, textW, maxLines = 3) do {
      yPosition += titleFm.getAscent
      if draw then g.drawString(line, textLeft, yPosition)
      yPosition += titleFm.getDescent + 4
    }
    if subtitle.nonEmpty then {
      yPosition += 14
      g.setFont(regular.deriveFont(32f))
      g.setColor(SubCol)
      val sfm = g.getFontMetrics
      yPosition += sfm.getAscent
      if draw then g.drawString(ellipsize(g, subtitle, textW), textLeft, yPosition)
      yPosition += sfm.getDescent
    }
    yPosition
  }

  /** The card encoded for serving: JPEG at [[JpegQuality]]. */
  def encodeCard(img: BufferedImage): Array[Byte] = toJpeg(img, JpegQuality, fullChroma = false)

  /** A card's BASE encoded for the worker's cache: JPEG at 0.95 with full-resolution chroma (4:4:4).
   *  It is decoded again for every ratings change, so it must carry as little loss as possible into
   *  the card encoded from it. Measured on red text over cyan (OgCardBaseLayerSpec): 4:4:4 is 356 KB
   *  at a mean error of 3.1 per pixel, the default 4:2:0 199 KB at 19.8 — a real card's base, mostly
   *  poster and dark gradient, is far smaller than that worst case. */
  def encodeBase(img: BufferedImage): Array[Byte] = toJpeg(img, BaseQuality, fullChroma = true)

  private val BaseQuality = 0.95f

  /** `img` as a JPEG at `quality`, default chroma sampling — the poster cache's encoding. */
  def encodeAtQuality(img: BufferedImage, quality: Float): Array[Byte] = toJpeg(img, quality, fullChroma = false)

  /** Test seam: an encode at any quality and chroma sampling, for the measurement behind [[encodeBase]]. */
  private[tools] def encodeWith(img: BufferedImage, quality: Float, fullChroma: Boolean): Array[Byte] = toJpeg(img, quality, fullChroma)

  private[tools] def applyHints(g: Graphics2D): Unit = {
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
    g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BILINEAR)
    g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
    g.setRenderingHint(RenderingHints.KEY_FRACTIONALMETRICS, RenderingHints.VALUE_FRACTIONALMETRICS_ON)
  }

  /** JPEG AND NOT PNG, BECAUSE A LOSSLESS PHOTOGRAPH IS HALF A MEGABYTE.
   *
   *  These cards are a full-bleed poster montage -- a photograph, with a
   *  gradient behind it and a few hundred pixels of text on top. PNG stores
   *  that losslessly: measured on a real card, 785 KB and 30 ms to deflate,
   *  against 205 KB and 13 ms at this quality. Nothing about the card wants
   *  lossless -- there is no transparency (the canvas is TYPE_INT_RGB), no flat
   *  colour to keep crisp, and the consumers are Facebook, Slack and iMessage
   *  previews that re-encode it anyway.
   *
   *  THE SIZE IS A HEAP PROBLEM AND NOT ONLY A BANDWIDTH ONE. The web's card cache
   *  held rendered cards, so at 785 KB a crawler sweeping the share cards
   *  fills it with hundreds of megabytes of live byte arrays -- which is what
   *  happened on 2026-09-04, when the old-gen floor on web-uk went from 29% to
   *  71% of its cap within two hours of the sweep starting.
   *
   *  QUALITY 0.85, not the ImageIO default (0.75): the card carries small white
   *  text over a dark gradient, which is where JPEG's chroma subsampling shows
   *  first. 0.85 is the point at which that text stays clean; the difference
   *  from 0.75 costs about 40 KB. */
  private def toJpeg(img: BufferedImage, quality: Float, fullChroma: Boolean): Array[Byte] = {
    val rgb  = opaque(img)
    val baos = new ByteArrayOutputStream()
    Using.resource(ImageIO.createImageOutputStream(baos)) { stream =>
      Using.resource(ImageIO.getImageWritersByFormatName("jpg").next()) { (writer: javax.imageio.ImageWriter) =>
        writer.setOutput(stream)
        val params = writer.getDefaultWriteParam
        params.setCompressionMode(ImageWriteParam.MODE_EXPLICIT)
        params.setCompressionQuality(quality)
        val metadata = writer.getDefaultImageMetadata(javax.imageio.ImageTypeSpecifier.createFromRenderedImage(rgb), params)
        if fullChroma then {
          // Every component at 1×1 sampling: the encoder's default halves chroma both ways (4:2:0).
          val tree = metadata.getAsTree("javax_imageio_jpeg_image_1.0")
          val sof  = element(element(tree).getElementsByTagName("sof").item(0))
          val specs = sof.getElementsByTagName("componentSpec")
          for k <- 0 until specs.getLength do {
            val spec = element(specs.item(k))
            spec.setAttribute("HsamplingFactor", "1"); spec.setAttribute("VsamplingFactor", "1")
          }
          metadata.setFromTree("javax_imageio_jpeg_image_1.0", tree)
        }
        writer.write(null, new IIOImage(rgb, null, metadata), params)
      }(using _.dispose())
    }
    baos.toByteArray
  }

  /** Cover-scale `p` to fill the (x, y, w, h) box, cropping the overflow
   *  (`object-fit: cover`), clipped to that box. */
  private[tools] def drawCover(g: Graphics2D, p: BufferedImage, x: Int, y: Int, w: Int, h: Int): Unit = {
    val prev  = g.getClip
    g.setClip(x, y, w, h)
    val scale = math.max(w.toDouble / p.getWidth, h.toDouble / p.getHeight)
    val sw    = math.round(p.getWidth * scale).toInt
    val sh    = math.round(p.getHeight * scale).toInt
    g.drawImage(p, x - (sw - w) / 2, y - (sh - h) / 2, sw, sh, null)
    g.setClip(prev)
  }

  /** `p` cover-scaled and cropped to exactly the film card's poster column
   *  ([[PosterSlotWidth]] × [[PosterSlotHeight]]) — what the worker's poster cache stores, so a
   *  render from the cache draws it 1:1. */
  def coverSlot(p: BufferedImage): BufferedImage = opaqueCopy(p, PosterSlotWidth, PosterSlotHeight)

  /** `p` as opaque RGB, the only colour model the JPEG encoder takes whole: transparency composited
   *  over the card's background, grayscale / palette / CMYK-derived pixels converted. A poster
   *  arrives in whatever model its site saved it in, and a PNG with alpha reaching the encoder
   *  untouched is what failed every render of 41 PL films on 2026-09-24 ("Bogus input colorspace"). */
  def opaque(p: BufferedImage): BufferedImage =
    if p.getType == BufferedImage.TYPE_INT_RGB then p else opaqueCopy(p, p.getWidth, p.getHeight)

  /** `p` cover-scaled onto a new opaque RGB canvas of `w` × `h`, over the card's background. */
  private def opaqueCopy(p: BufferedImage, w: Int, h: Int): BufferedImage = {
    val out = new BufferedImage(w, h, BufferedImage.TYPE_INT_RGB)
    val g   = out.createGraphics()
    try {
      applyHints(g)
      g.setColor(Bg); g.fillRect(0, 0, w, h)
      drawCover(g, p, 0, 0, w, h)
    } finally g.dispose()
    out
  }

  /** Cover-scale the film poster to the full-bleed left column. */
  private def drawPoster(g: Graphics2D, p: BufferedImage): Unit =
    drawCover(g, p, 0, 0, PosterW, PosterH)

  /** A row (wrapping to a second row if needed) of two-segment rating badges, from (`x`, `y`), at most `width` wide.
   *  Each badge is filled segment-by-segment while clipped to its rounded outer
   *  rect, so the outer corners are rounded (radius like the web's 3px, scaled)
   *  and the label/value seam stays square — exactly the web pill.
   *
   *  Returns the y of the bottom edge of the last badge row, so the caller can
   *  place the director/synopsis directly beneath however many rows wrapped. `scale` sizes the
   *  pills: the city card draws them at the site's 25px, five sixths of the film card's. */
  private[tools] def drawBadges(g: Graphics2D, badges: Seq[Badge], x: Int, y: Int, width: Int, scale: Float = 1f): Int = {
    val pill   = new PillMetrics(g, scale)
    val placed = placedBadges(pill, badges, width)
    placed.foreach { case (badge, segmentWidths, dx, dy) => paintBadge(g, pill, badge, segmentWidths, x + dx, y + dy) }
    y + rowsHeight(pill, placed)
  }

  /** How tall the rows of `badges` [[drawBadges]] draws `width` wide are. */
  private[tools] def badgesHeight(g: Graphics2D, badges: Seq[Badge], width: Int, scale: Float = 1f): Int = {
    val pill = new PillMetrics(g, scale)
    rowsHeight(pill, placedBadges(pill, badges, width))
  }

  /** Each of `badges` with its segments' widths and its place in rows at most `width` wide, from the first row's left. */
  private def placedBadges(pill: PillMetrics, badges: Seq[Badge], width: Int): Seq[(Badge, Seq[Int], Int, Int)] = {
    var dx = 0
    var dy = 0
    badges.map { b =>
      val segmentWidths = b.segs.map(pill.width)
      val badgeWidth    = segmentWidths.sum
      if dx + badgeWidth > width && dx > 0 then { dx = 0; dy += pill.height + 12 }
      val placed = (b, segmentWidths, dx, dy)
      dx += badgeWidth + pill.gap
      placed
    }
  }

  /** The height of the rows `placed` fill: down to the last badge's bottom edge (one row's, for none). */
  private def rowsHeight(pill: PillMetrics, placed: Seq[(Badge, Seq[Int], Int, Int)]): Int = placed.lastOption.fold(0)(_._4) + pill.height

  /** A rating pill's fonts and spacing at `scale`, measured on `g`; every pill is as tall as the bold metrics. */
  private final class PillMetrics(g: Graphics2D, scale: Float) {
    private val labelFont = bold.deriveFont(30f * scale)
    private val valueFont = regular.deriveFont(30f * scale)
    def font(s: Seg): Font            = if s.bold then labelFont else valueFont
    def metrics(s: Seg): FontMetrics  = g.getFontMetrics(font(s))
    def padX(s: Seg): Int             = math.round(s.padX * scale)
    def width(s: Seg): Int            = metrics(s).stringWidth(s.text) + padX(s) * 2
    val gap: Int                      = math.round(14 * scale)
    val arc: Float                    = 16f * scale
    val height: Int = {
      val reference = g.getFontMetrics(labelFont)
      reference.getAscent + reference.getDescent + math.round(11 * scale) * 2
    }
  }

  /** One badge at (x, y), its segments filled side by side while clipped to its rounded outer rect. */
  private def paintBadge(g: Graphics2D, pill: PillMetrics, badge: Badge, segmentWidths: Seq[Int], x: Int, y: Int): Unit = {
    val saved = g.getClip
    g.setClip(new RoundRectangle2D.Float(x.toFloat, y.toFloat, segmentWidths.sum.toFloat, pill.height.toFloat, pill.arc, pill.arc))
    var segmentX = x
    for (s, segmentWidth) <- badge.segs.zip(segmentWidths) do {
      val fm = pill.metrics(s)
      g.setColor(s.bg)
      g.fillRect(segmentX, y, segmentWidth, pill.height)
      g.setColor(s.fg)
      g.setFont(pill.font(s))
      g.drawString(s.text, segmentX + pill.padX(s), y + (pill.height - (fm.getAscent + fm.getDescent)) / 2 + fm.getAscent)
      segmentX += segmentWidth
    }
    g.setClip(saved)
  }

  /** Greedy word-wrap to `maxLines`; if more lines remain, the last kept line
   *  is ellipsised so an over-long title never spills past the card. */
  private[tools] def wrap(g: Graphics2D, text: String, maxW: Int, maxLines: Int): Seq[String] = {
    val all = wrapAll(g, text, maxW)
    if all.length <= maxLines then all
    else all.take(maxLines - 1) :+ ellipsize(g, all.drop(maxLines - 1).mkString(" "), maxW)
  }

  /** Greedy word-wrap: each word joins the line before it while that still fits `maxW`, else starts a line (a word
   *  wider than `maxW` gets a line of its own). */
  private def wrapAll(g: Graphics2D, text: String, maxW: Int): Seq[String] = {
    val fm    = g.getFontMetrics
    val words = text.trim.split("\\s+").filter(_.nonEmpty).toSeq
    val lines = words.foldLeft(Vector.empty[String]) { (lines, word) =>
      lines.lastOption.map(last => s"$last $word").filter(fm.stringWidth(_) <= maxW) match {
        case Some(longer) => lines.dropRight(1) :+ longer
        case None         => lines :+ word
      }
    }
    if lines.isEmpty then Seq("") else lines
  }

  /** Trim `s` with a trailing ellipsis until it fits `maxW`. */
  private def ellipsize(g: Graphics2D, s: String, maxW: Int): String = {
    val fm = g.getFontMetrics
    if fm.stringWidth(s) <= maxW then s
    else {
      val ell = "…"
      var end = s.length
      while end > 0 && fm.stringWidth(s.substring(0, end) + ell) > maxW do end -= 1
      s.substring(0, end).trim + ell
    }
  }
}
