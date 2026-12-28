package controllers

import java.time.Instant

import models.{UserId, UserState}
import play.api.Logging
import play.api.libs.json.{JsNull, JsValue, Json, Reads}
import play.api.mvc.*
import services.users.{HiddenFilmsChange, UserLookup, UserStateRepository}
import tools.WireReads

/**
 * REST endpoint for the authenticated user's personalization state — the
 * per-country hidden films and the language pick.
 *
 * `hiddenFilms()` / `hideFilm()` / `unhideFilm()` / `clearHiddenFilms()` are
 * the granular, per-country hidden-films API: `ETag`/`Last-Modified` + 304
 * support on the read side, idempotent per-title writes on the other.
 *
 * `get()`/`put()` (`/api/me/state`) carry the language pick, which has no
 * granular successor — it's a single explicit pick, not a set. They once
 * carried the global `hiddenFilms`/`disabledCinemas` sets too; every client
 * since app 2.0.9 (2026-09-20), and the web, sends `{"language": …}` alone, so
 * `put()` now writes language only and IGNORES any set an ancient build still
 * sends (see `put()`). `get()` still answers with the stored, now-frozen sets
 * beside the language, because the pre-2.0.9 iOS decoder required
 * `hiddenFilms` and a build that old may still be installed:
 *   { "hiddenFilms":     [titles…],                       // frozen, never written
 *     "disabledCinemas": [cinema display names…],         // frozen, never written
 *     "language":        "pl" | "en" | "de" | "es" | null }
 */
class UserStateController(
  cc:                   ControllerComponents,
  userStateRepository:   UserStateRepository,
  userLookup:           UserLookup,
  // Stamps every change; the stored stamps' newer-than rules compare against it.
  clock:                java.time.Clock
) extends AbstractController(cc) with Logging {
  import UserStateController.*

  // Every action here answers for the signed-in visitor through the SAME check
  // `/api/me` uses (`SignedInUser.forUserId`: a 401 for anonymous AND for a
  // session revoked since it was issued, a per-user 503 for a user row that
  // could not be read), rather than trusting the session cookie's bare
  // `userId` claim on its own. Trusting the claim alone (as this controller did
  // before 2026-09-20) meant a session `/api/me` had already rejected — revoked,
  // or its user row deleted — could still read and write this endpoint's state
  // indefinitely; `SignedInUser` is the one place that knows how to tell a
  // still-valid cookie from a stale one.

  /** `onRead` over this user's stored state — an empty one when they have none yet — or
   *  a 503 when it could not be READ. The empty state is a real answer ("nothing hidden"),
   *  with a validator a client caches, so a store that failed must never produce it. */
  private def readState(userId: UserId, now: Instant)(onRead: UserState => Result): Result = {
    val stored = scala.util.Try(userStateRepository.find(userId).getOrElse(UserState.empty(userId, now)))
    stored.failed.foreach(e => logger.warn(s"UserStateController: state for $userId unreadable: ${e.getClass.getSimpleName}: ${e.getMessage}"))
    stored.fold(_ => ServiceUnavailable(Json.obj("error" -> "state unavailable")), onRead)
  }

  // Every action here answers about ONE person, so every answer says so — see
  // `PerUserResponse`. Since the HTML pages stopped carrying a signed-in visitor
  // at all, these endpoints and `/api/me` are the ENTIRE per-user surface, and a
  // cached copy of one is the whole privacy failure the split was meant to end.
  def get(): Action[AnyContent] = Action { request =>
    val now = clock.instant()
    SignedInUser.forUserId(request, userLookup)(userId => readState(userId, now)(state => Ok(toJson(state))))
  }

  /** `GET /api/me/:country/hidden-films` — the hiddenFilms-only successor to
   *  `get()`, scoped to ONE country: unlike a cinema display name, a film
   *  title is not globally unique across countries, so the legacy single
   *  global `hiddenFilms` set (still served, frozen, by `get()`) can't be the
   *  per-country model's foundation — this reads `hiddenFilmsByCountry`
   *  instead. `country` is part of the path (not a query param) and must be
   *  a recognised code, or 400.
   *
   *  Conditional: a request already holding the current content (`If-None-Match`)
   *  or a still-current freshness bound (`If-Modified-Since`) gets a bodiless
   *  `304`, following the precedence HTTP requires — `If-None-Match`, when
   *  present, is authoritative and `If-Modified-Since` is not even consulted
   *  (RFC 7232 §3.3), since only the ETag reflects hiddenFilms specifically:
   *  `updatedAt` is still the whole row's timestamp, so a language pick
   *  (`PUT /api/me/state`) would otherwise look like a hiddenFilms change too.
   *
   *  disabledCinemas is deliberately absent from both the payload and the
   *  validators — it stopped being a server-synced field (device-local now).
   */
  def hiddenFilms(country: String): Action[AnyContent] = Action { request =>
    val now = clock.instant()
    inSignedInCountry(request, country) { (userId, signedInCountry) =>
      readState(userId, now)(hiddenFilmsAnswer(_, signedInCountry.code, request))
    }
  }

  /** The read-through answer: a 304 when the request's validators still match `state`, else the bucket. */
  private def hiddenFilmsAnswer(state: UserState, countryCode: String, request: RequestHeader): Result = {
    val hidden = state.hiddenFilmsByCountry.getOrElse(countryCode, Set.empty)
    val etag   = hiddenFilmsETag(hiddenFilmsJson(hidden))
    if ConditionalResponse.clientHolds(request, etag, state.updatedAt) then
      NotModified.withHeaders("ETag" -> etag, "Last-Modified" -> ConditionalResponse.httpDate(state.updatedAt))
    else hiddenFilmsOk(hidden, state.updatedAt)
  }

  /** `PUT /api/me/:country/hidden-films/:title` — hide one film. Idempotent:
   *  hiding an already-hidden title is a no-op success, same 200 shape as
   *  every other outcome. `title` travels URL-encoded in the path (Play
   *  decodes it before this method ever sees it) — a client MUST
   *  percent-encode it the same way a query value would be (`encodeURIComponent`
   *  / `addingPercentEncoding` / `Uri.encode` — see each platform's existing
   *  share-link encoding for the precedent), since titles routinely carry
   *  spaces, non-ASCII text, and punctuation, occasionally even `/`.
   *
   *  Responds with the SAME shape as `hiddenFilms()`'s 200 — body, `ETag`,
   *  `Last-Modified` — so a client that just wrote doesn't need a follow-up
   *  GET to learn its new validators.
   *
   *  Bounded: a title over [[UserStateController.MaxTitleLength]] is a 400, and
   *  a NEW title into a bucket already holding
   *  [[UserStateController.MaxHiddenPerCountry]] is a 413 — nothing written
   *  either way. The bound is checked by the store inside the same atomic
   *  write (see `HiddenFilmsChange.Hide`), so parallel hides can't overshoot it;
   *  the title missing from the bucket the store answers with is the refusal. */
  def hideFilm(country: String, title: String): Action[AnyContent] = Action { request =>
    val now = clock.instant()
    inSignedInCountry(request, country) { (userId, c) =>
      hideRefusal(title).getOrElse(
        changeHiddenFilms(userId, c.code, HiddenFilmsChange.Hide(title, MaxHiddenPerCountry), now)(hideAnswer(title, _, _)))
    }
  }

  /** `DELETE /api/me/:country/hidden-films/:title` — unhide one film.
   *  Idempotent: unhiding a title that was never hidden (or already unhidden)
   *  is a no-op success. See `hideFilm` for the encoding note and response shape. */
  def unhideFilm(country: String, title: String): Action[AnyContent] = Action { request =>
    val now = clock.instant()
    inSignedInCountry(request, country)((userId, c) => changeHiddenFilms(userId, c.code, HiddenFilmsChange.Unhide(title), now)(hiddenFilmsOk))
  }

  /** `DELETE /api/me/:country/hidden-films` — unhide everything in ONE
   *  country. Other countries' buckets are untouched — this is deliberately
   *  narrower than "clear everything", matching how `hiddenFilms()` reads
   *  only one country at a time. */
  def clearHiddenFilms(country: String): Action[AnyContent] = Action { request =>
    val now = clock.instant()
    inSignedInCountry(request, country)((userId, c) => changeHiddenFilms(userId, c.code, HiddenFilmsChange.Clear, now)(hiddenFilmsOk))
  }

  /** `answer` for the signed-in user in the country the path names: a 401 signed out, else a 400 for a country code
   *  we do not know. */
  private def inSignedInCountry(request: RequestHeader, country: String)(answer: (UserId, models.Country) => Result): Result =
    SignedInUser.forUserId(request, userLookup) { userId =>
      models.Country.byCode(country).toRight(unrecognisedCountry(country)).fold(identity, answer(userId, _))
    }

  /** Shared by `hideFilm`/`unhideFilm`/`clearHiddenFilms`: one atomic write to
   *  THIS country's bucket only (see `UserStateRepository.changeHiddenFilms`),
   *  answered from the bucket and `updatedAt` the store holds right after it —
   *  never a copy computed here, which a concurrent write could already have
   *  moved past. An applied change always bumps `updatedAt`, even a no-op one —
   *  same "every write bumps it" behaviour the language PUT has. A 503 when the
   *  store could not write at all. */
  private def changeHiddenFilms(userId: UserId, country: String, change: HiddenFilmsChange, now: Instant)(respond: (Set[String], Instant) => Result): Result =
    userStateRepository.changeHiddenFilms(userId, country, change, now)
      .fold(ServiceUnavailable(Json.obj("error" -> "hidden films could not be saved — retry")))(state =>
        respond(state.hiddenFilmsByCountry.getOrElse(country, Set.empty), state.updatedAt))

  /** `PUT /api/me/state` — the language pick. `language` present and a known
   *  code sets it, an explicit `null` clears it, an unknown code or non-string
   *  is a 400; absent leaves the stored pick alone and writes nothing at all.
   *
   *  Every other key is IGNORED, including the retired `hiddenFilms` /
   *  `disabledCinemas` sets — never written, never validated. Only a pre-2.0.9
   *  app build still sends them, beside its language; refusing the body would
   *  lose that language too, for a set the server stopped keeping. The answer
   *  is the stored state after the write, same shape as `get()`. */
  def put(): Action[JsValue] = Action(parse.json) { request =>
    val now = clock.instant()
    SignedInUser.forUserId(request, userLookup) { userId =>
      languageFrom(request.body).fold(why => BadRequest(Json.obj("error" -> why)), changeLanguage(userId, _, now))
    }
  }

  /** The `PUT /api/me/state` answer for a language change asked: the stored state when none was, else the state after the write. */
  private def changeLanguage(userId: UserId, change: Option[Option[String]], now: Instant): Result =
    change.fold(readState(userId, now)(state => Ok(toJson(state)))) { language =>
      userStateRepository.setLanguage(userId, language, now)
        .fold(ServiceUnavailable(Json.obj("error" -> "state could not be saved — retry")))(state => Ok(toJson(state)))
    }
}

object UserStateController {

  /** The 400 for a country code the path names that we do not know. */
  private def unrecognisedCountry(country: String): Result =
    Results.BadRequest(Json.obj("error" -> s"unrecognised country '$country'"))

  /** The 400 for a title too long to hide, if it is. */
  private def hideRefusal(title: String): Option[Result] =
    Option.when(title.length > MaxTitleLength)(Results.BadRequest(Json.obj("error" -> s"title longer than $MaxTitleLength characters")))

  /** The answer to a hide the store applied: the bucket it holds now, or a 413 when `title` did not make it in. */
  private def hideAnswer(title: String, hidden: Set[String], updatedAt: Instant): Result =
    if hidden.contains(title) then hiddenFilmsOk(hidden, updatedAt)
    else Results.EntityTooLarge(Json.obj("error" -> s"at most $MaxHiddenPerCountry hidden films per country"))

  /** The 200 shape `hiddenFilms()`'s non-304 branch and every write action share: the hiddenFilms-only body plus
   *  fresh `ETag`/`Last-Modified`. */
  private def hiddenFilmsOk(hidden: Set[String], updatedAt: Instant): Result = {
    val body = hiddenFilmsJson(hidden)
    Results.Ok(body).withHeaders("ETag" -> hiddenFilmsETag(body), "Last-Modified" -> ConditionalResponse.httpDate(updatedAt))
  }

  /** Longest title a per-country hide accepts — far past any real one (the
   *  longest in the corpus is under 200 characters), short of anything that is
   *  just padding. Longer → 400. */
  val MaxTitleLength = 500

  /** Most titles one country's hidden-films bucket may hold. Hiding a NEW title
   *  past it → 413; re-hiding one already there and unhiding always succeed.
   *  A country shows a few hundred films a month, so a human never gets here;
   *  what it bounds is a script growing one row toward Mongo's 16 MB limit. */
  val MaxHiddenPerCountry = 5000

  /** Render a `UserState` to its wire JSON. Sorted lists at the wire
   *  edge so the response is deterministic (helps caching and makes
   *  spec assertions stable); the in-memory model stays a Set. The two
   *  global sets are frozen — kept only for the pre-2.0.9 decoders (see the
   *  class doc).
   */
  def toJson(state: UserState): JsValue = Json.obj(
    "hiddenFilms"     -> state.hiddenFilms.toSeq.sorted,
    "disabledCinemas" -> state.disabledCinemas.toSeq.sorted,
    "language"        -> state.language
  )

  /** Render just the hiddenFilms set — the `hiddenFilms()` action's body. */
  def hiddenFilmsJson(hiddenFilms: Set[String]): JsValue = Json.obj(
    "hiddenFilms" -> hiddenFilms.toSeq.sorted
  )

  /** Strong ETag over `body`'s bytes — a quoted 16-hex-char SHA-256 prefix,
   *  same shape as [[models.Catalog.etag]]. Computed per request (this is
   *  per-user state, not a per-build constant), but cheap: the body is a
   *  handful of titles, not the whole catalog.
   */
  def hiddenFilmsETag(body: JsValue): String =
    tools.Digest.contentEtag(Json.stringify(body))

  /** The language change a `PUT /api/me/state` body asks for: `None` when the
   *  body carries no `language` (keep the stored pick), `Some(None)` for an
   *  explicit `null` (clear it — no client sends one today), `Some(Some(code))`
   *  for a known code. Left with a hint for an unknown code or a non-string.
   *  Every other key is ignored — see `put()`. */
  def languageFrom(body: JsValue): Either[String, Option[Option[String]]] =
    body.as[LanguagePick] match {
      case LanguagePick.Unstated  => Right(None)
      case LanguagePick.Cleared   => Right(Some(None))
      case LanguagePick.Named(code) if LanguageNames.Codes.contains(code) => Right(Some(Some(code)))
      case LanguagePick.Named(code) => Left(s"language must be one of ${LanguageNames.Codes.mkString(", ")}, got $code")
      case LanguagePick.NotText   => Left("language must be a string")
    }

  /** What a `PUT /api/me/state` body says of `language`: nothing, an explicit `null`, a string, or something else. */
  enum LanguagePick {
    case Unstated, Cleared, NotText
    case Named(code: String)
  }

  given Reads[LanguagePick] = WireReads.present("language").map {
    case None         => LanguagePick.Unstated
    case Some(JsNull) => LanguagePick.Cleared
    case Some(other)  => other.asOpt[String].fold[LanguagePick](LanguagePick.NotText)(LanguagePick.Named(_))
  }
}
