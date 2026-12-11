package models

/** The kinds of network-touching work whose recency we track so a scheduler can
 *  skip it when it was done recently enough. Each kind owns a short `label` that
 *  prefixes its `services.freshness.FreshnessStore` key (e.g. `imdb|<documentId>`), so the label must
 *  stay stable — it's the on-disk key shape, not just a display string. */
sealed trait FreshnessKind {
  def label: String

  /** The tmdbId-keyed dedup/freshness key of this kind, `<label>|tmdb:<id>`, in ONE place. Four stores key on this exact
   *  string — freshness, the task queue's dedup, the rating cadence and the enrichment-attempt log — and the /debug page
   *  joins all four on it, so a second spelling would not fail to compile: it would silently show an empty history. */
  def tmdbKey(tmdbId: TmdbId): String = s"$label|tmdb:$tmdbId"
}

object FreshnessKind {
  case object CinemaScrape  extends FreshnessKind { val label = "scrape"  }
  case object DetailEnrich  extends FreshnessKind { val label = "detail"  }
  case object TmdbResolve   extends FreshnessKind { val label = "tmdb"    }
  case object ImdbRating    extends FreshnessKind { val label = "imdb"    }
  case object FilmwebRating extends FreshnessKind { val label = "fw"      }
  case object RtRating      extends FreshnessKind { val label = "rt"      }
  case object McRating      extends FreshnessKind { val label = "mc"      }

  val all: Seq[FreshnessKind] =
    Seq(CinemaScrape, DetailEnrich, TmdbResolve, ImdbRating, FilmwebRating, RtRating, McRating)

  def byLabel(s: String): Option[FreshnessKind] = all.find(_.label == s)
}
