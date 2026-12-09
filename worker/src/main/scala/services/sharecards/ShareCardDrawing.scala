package services.sharecards

import java.time.{Clock, Instant}
import javax.imageio.ImageIO

import scala.util.Try

import play.api.Logging
import tools.OgCardRenderer

/**
 * The drawing of a film's share card for a render: on its current BASE (everything but the rating badges, kept as the
 * film's one high-quality JPEG under `.base/`, stamped with every non-rating input and the poster) plus the badges
 * (`base_hit`); on a base rebuilt from the film's cached POSTER (`base_rebuild`) -- never from an older base or card,
 * so no card is more than one q95 step from its poster; or, for a film without a working poster, whole (`full`).
 * Each card is written over the film's one card file ([[ShareCardStore]]); what to draw is
 * [[ShareCardService.render]]'s.
 */
final class ShareCardDrawing(store: ShareCardStore, posters: ShareCardPosters, metrics: ShareCardMetrics, clock: Clock)
  extends Logging {

  /** The render's outcome for `next` under `mode`, and the card version on disk after it, `existing` the card current
   *  for `next` already. A card on disk asked for AFTER these inputs (another replica's newer render) supersedes
   *  this render: nothing is written. */
  def drawn(next: ShareCardInputs, existing: Option[String], first: Boolean, askedAt: Option[Instant],
            mode: RenderMode, superseded: Option[() => Boolean] = None): (String, Option[String]) =
    Try(new CardDrawing(next, existing, first, Commit(askedAt, superseded)).drawn(mode)).recover { case e: CardSuperseded =>
      logger.info(s"share card: ${next.filmId} not written — ${e.getMessage}")
      (ShareCardMetrics.Outcome.Superseded, Option.empty[String])
    }.fold(throw _, identity)

  /** One render's drawing of `next`'s card: on its current base, on a rebuilt base, or without a poster.
   *  Anything thrown while drawing is this card's failure — counted, and the task retried — never an exception
   *  out of the task. Except a card on disk asked for AFTER these inputs (another replica's newer render, see
   *  `ShareCardStore`), or a newer ask this process took while drawing: that is supersession, and ends the render. */
  private final class CardDrawing(next: ShareCardInputs, existing: Option[String], first: Boolean, commit: Commit) {
    /** The render's outcome under `mode`, and the card version on disk after it: the first step of
     *  [[ShareCardDrawing.plan]] that draws, else the plan's own answer. */
    def drawn(mode: RenderMode): (String, Option[String]) = {
      val plan = ShareCardDrawing.plan(existing, mode, existing.exists(next.isPosterless), next.posterUrls.isEmpty)
      plan.steps.iterator.flatMap { case (step, outcome) => attempt(step).map(version => (outcome, Some(version))) }
        .nextOption().getOrElse(plan.failed)
    }

    private def attempt(step: ShareCardDrawing.Step): Option[String] = step match {
      case ShareCardDrawing.Step.Poster(retry) => withPoster(retry)
      case ShareCardDrawing.Step.Whole         => posterless()
    }

    private def drawing(draw: => Option[String]): Option[String] =
      try draw
      catch {
        case superseded: CardSuperseded => throw superseded
        case e: Exception =>
          logger.error(s"share card: ${next.filmId} could not be drawn: ${e.getClass.getSimpleName}: ${e.getMessage}"); None
      }

    private def withPoster(retry: Boolean): Option[String] =
      drawing(onBase(next, first, commit).orElse(rebuildBase(next, first, retry, commit)))

    private def posterless(): Option[String] = drawing(Some(drawWhole(next, first, commit)))
  }

  /** What a card write checks at its commit: the ask it renders ([[ShareCardStore.writeAtomically]]'s `asked`) and
   *  whether a newer ask in this process superseded it. */
  private final case class Commit(askedAt: Option[Instant], superseded: Option[() => Boolean])

  private def slot(next: ShareCardInputs, hasPoster: Boolean) = OgCardRenderer.badgeSlot(next.title, next.subtitle, hasPoster)

  /** When the film was first published, as its card should record it. */
  private def publishedAt(next: ShareCardInputs, first: Boolean): Option[Instant] =
    store.published(store.cardPath(next.filmId)).orElse(Option.when(first)(clock.instant()))

  private def writeCard(next: ShareCardInputs, image: java.awt.image.BufferedImage, version: String, first: Boolean,
                        commit: Commit): String = {
    store.writeAtomically(store.cardPath(next.filmId), OgCardRenderer.encodeCard(image), version, publishedAt(next, first),
      commit.askedAt, commit.superseded)
    version
  }

  /** The card drawn on the film's base, when that base is current for one of `next`'s posters. */
  private def onBase(next: ShareCardInputs, first: Boolean, commit: Commit): Option[String] = {
    val path = store.basePath(next.filmId)
    store.version(path).flatMap(v => next.posterUrls.find(url => next.baseVersion(Some(url)) == v))
      .flatMap(url => tools.FileRead.of(ImageIO.read(path.toFile)).map(url -> _))
      .map { case (url, base) =>
        metrics.renderPath(ShareCardMetrics.Path.BaseHit)
        writeCard(next, OgCardRenderer.withBadges(base, slot(next, hasPoster = true), next.badges), next.version(Some(url)), first, commit)
      }
  }

  /** The base rebuilt from the film's (cached) poster and kept, then the card drawn on it. */
  private def rebuildBase(next: ShareCardInputs, first: Boolean, retry: Boolean, commit: Commit): Option[String] =
    posters.load(next.filmId, next.posterUrls, retry).map { case (url, poster) =>
      val base = OgCardRenderer.renderBase(next.title, next.subtitle, Some(poster), next.host, next.director, next.synopsis)
      store.writeAtomically(store.basePath(next.filmId), OgCardRenderer.encodeBase(base), next.baseVersion(Some(url)))
      metrics.renderPath(ShareCardMetrics.Path.BaseRebuild)
      writeCard(next, OgCardRenderer.withBadges(base, slot(next, hasPoster = true), next.badges), next.version(Some(url)), first, commit)
    }

  /** A posterless card, drawn whole. */
  private def drawWhole(next: ShareCardInputs, first: Boolean, commit: Commit): String = {
    val image = OgCardRenderer.renderImage(next.title, next.subtitle, next.badges, None, next.host, next.director, next.synopsis)
    metrics.renderPath(ShareCardMetrics.Path.Full)
    writeCard(next, image, next.version(None), first, commit)
  }
}

object ShareCardDrawing {
  import ShareCardMetrics.Outcome

  /** One way of drawing a card: on a poster (a retry of a card drawn without one, or not), or whole without one. */
  enum Step { case Poster(retry: Boolean); case Whole }

  /** What a render does: the `steps` to try in order, each with the outcome it reports when it draws, and the outcome
   *  and card version when none does (nothing to draw, or every step failed). */
  final case class Plan(steps: List[(Step, String)], failed: (String, Option[String]))

  /** The plan for a render under `mode`, `existing` the card current for its inputs, `posterless` whether that card
   *  was drawn without its poster, `noPosterUrls` whether the film lists no poster at all. */
  def plan(existing: Option[String], mode: RenderMode, posterless: Boolean, noPosterUrls: Boolean): Plan = {
    val failed = (Outcome.Failed, Option.empty[String])
    existing match {
      case Some(version) if mode == RenderMode.PosterRetry && posterless =>
        Plan(List(Step.Poster(retry = true) -> Outcome.Rendered), (Outcome.Existing, Some(version)))
      case Some(version)        => Plan(Nil, (Outcome.Existing, Some(version)))
      case None if noPosterUrls => Plan(List(Step.Whole -> Outcome.Rendered), failed)
      case None                 => Plan(List(Step.Poster(retry = false) -> Outcome.Rendered, Step.Whole -> Outcome.RenderedNoPoster), failed)
    }
  }
}
