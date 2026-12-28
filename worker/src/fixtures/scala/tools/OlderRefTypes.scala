package tools

import scala.compiletime.asMatchable

import scala.annotation.{nowarn, unused}

/**
 * Identity types reached under the name the ref gives them. scripts/identity-slice, scripts/title-trace and
 * scripts/identity-what-if drop this checkout's tool files (their TOOL_FILES, this one among them) into every ref they
 * decide under, so a tool file naming a type by its newer name fails its compile in a ref from before the rename; named
 * through this object, it compiles in either. Both packages are imported in a scope that is `@nowarn("msg=unused
 * import")`: the one a ref does not keep the type in is unused there.
 */
@nowarn("msg=unused import")
object OlderRefTypes {
  import services.identity.*
  import services.identity.measures.*
  import services.identity.vocabulary.*
  // IdentityMeasures, in whichever package the ref keeps it: services.identity before 2026-11-20, services.identity.measures since
  import IdentityMeasures.*

  /** TMDB's record of a candidate film: `IdentityMeasures.Film` before 2026-11-20, then `services.identity.Film`, and
   *  `services.identity.measures.Film` since the measures' package (2026-11-20, lane P6). */
  type TmdbFilm = Film

  /** The record of a film known by its title alone. */
  def tmdbFilm(title: String): TmdbFilm = Film(title)

  /** An operator's pin: `services.identity.Pin` before 2026-11-20, `services.identity.vocabulary.Pin` since. */
  type OperatorPin = Pin

  // The film ids typed since 2026-12-10 (`models.TmdbId`, `models.ImdbId`), or the raw `Int` and `String` a ref from before
  // then names them by: `RawIds` is imported outside `models`, whose own type shadows it where the ref has one.
  private object RawIds {
    type TmdbId = Int
    object TmdbId { def apply(value: Int): Int = value }
    type ImdbId = String
    object ImdbId { def apply(value: String): String = value }
    extension (id: Int) def value: Int = id
    extension (id: String) def value: String = id
  }
  import RawIds.*
  object FilmIds {
    import models.*

    /** A film's TMDB id, as the ref types it. */
    type RefTmdbId = TmdbId
    def tmdbId(value: Int): RefTmdbId = TmdbId(value)
    def numberOf(id: RefTmdbId): Int = id.value
    /** A title's IMDb id, as the ref types it. */
    type RefImdbId = ImdbId
    def imdbId(value: String): RefImdbId = ImdbId(value)
    def textOf(id: RefImdbId): String = id.value
  }

  // The decorator base the replay's fetches extend since 2026-12-16 (`tools.StringMemberDecorator`), or, in a ref from
  // before it, the bare trait they extended until then: `RawDecorators` is imported outside `tools`, whose own type
  // shadows it where the ref has one. It cannot extend ForwardingHttpFetch, which the oldest ref has not either.
  private[tools] object RawDecorators {
    abstract class StringMemberDecorator(@unused delegate: HttpFetch) extends HttpFetch // delegate: the ref's own base takes it
  }
  import RawDecorators.*
  object Decorators {
    import tools.*

    /** The base of a replay's fetch whose logic sits in its String members, as the ref has it. */
    type RefStringMemberDecorator = StringMemberDecorator
  }

  // A venue's title-rule key: `services.titles.rules.TitleRuleKey` since it became an opaque type, or, in a ref from
  // before that, the raw `String` its object's `of` returned: `RawRuleKeys` is imported outside the rules package, whose
  // own type shadows it where the ref has one (an object alone, as the older refs have, binds no type).
  private object RawRuleKeys {
    type TitleRuleKey = String
  }
  import RawRuleKeys.*
  object RuleKeys {
    import services.titles.rules.*

    /** A venue's title-rule key, as the ref types it. */
    type RefTitleRuleKey = TitleRuleKey
  }

  /** A take's judgement as the slice tools print it, from what the ref's `UnmatchedClusters.verdict` returns: a
   *  `TakeJudgements.Verdict` since 2026-12-07 (16810dfe43), an `Option[Boolean]` before (`Some(true)` right). The
   *  ref's type cannot be named in both, so the value is read by shape. */
  def judgementWord(verdict: Any): String = verdict.asMatchable match {
    case Some(true)  => "RIGHT"
    case Some(false) => "WRONG"
    case None        => "UNJUDGED"
    case named       => named.toString match {
        case "Confirmed" => "RIGHT"
        case "Denied"    => "WRONG"
        case "Unjudged"  => "UNJUDGED"
        case other       => other
      }
  }
}
