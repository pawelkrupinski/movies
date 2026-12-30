package controllers

import models.UserId

import tools.SpecPool
import models.UserState
import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsNull, Json}
import play.api.test.Helpers.*
import play.api.test.{FakeRequest, Helpers}
import services.users.{AccountDeletion, HiddenFilmsChange, InMemoryUserRepository, InMemoryUserStateRepository}

import java.time.Instant

class UserStateControllerSpec extends AnyFlatSpec with Matchers {

  // The controller stamps changes on this clock; the rows a test seeds are stamped from it too.
  private val specClock = java.time.Clock.fixed(Instant.parse("2026-06-01T10:00:00Z"), java.time.ZoneOffset.UTC)

  // Every action now routes through `SignedInUser` (see `signedInUserId`),
  // not just a bare session `userId` claim — so a test session names a real
  // row here, or the request 401s regardless of what the session carries.
  // Fields beyond `id` are arbitrary; nothing here asserts on them.
  private def testUser(id: String): models.User = models.User(
    id = UserId(id), provider = "google", providerSub = s"G-$id",
    email = Some(s"$id@example.com"), displayName = Some(id), avatarUrl = None,
    createdAt = specClock.instant(), lastSeenAt = specClock.instant()
  )

  private def fixture(
    prefilled:       Option[UserState] = None,
    stateRepository: InMemoryUserStateRepository = new InMemoryUserStateRepository,
    userRepository:  InMemoryUserRepository = new InMemoryUserRepository
  ): (UserStateController, InMemoryUserStateRepository, InMemoryUserRepository) = {
    userRepository.upsert(testUser("u1")) // the suite's default signed-in identity
    prefilled.foreach(stateRepository.upsert)
    (new UserStateController(Helpers.stubControllerComponents(), stateRepository, userRepository, specClock), stateRepository, userRepository)
  }

  /** `GET /api/me/state` as the signed-in u1. */
  private def getState(ctl: UserStateController) = ctl.get()(FakeRequest("GET", "/api/me/state").withSession("userId" -> "u1"))

  /** `PUT /api/me/state` as the signed-in u1, with `body`. */
  private def putState(ctl: UserStateController, body: play.api.libs.json.JsObject) =
    ctl.put()(FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1").withBody(body))

  /** Hidden films in two country buckets, the second sharing a title with the first. */
  private val hiddenInPlAndUs = Map("pl" -> Set("Madagaskar", "Sing"), "us" -> Set("Sing"))

  /** u1's hidden titles in `country`, as storage holds them now. */
  private def hiddenAfter(repository: InMemoryUserStateRepository, country: String): Set[String] =
    repository.find(UserId("u1")).value.hiddenFilmsByCountry(country)

  /** `DELETE /api/me` over the same stores. */
  private def accountController(states: InMemoryUserStateRepository, users: InMemoryUserRepository): AccountController =
    new AccountController(Helpers.stubControllerComponents(), new AccountDeletion(users, states), users)

  /** Counts `find` calls, so a spec can say how often storage was read. */
  private class CountingUserStateRepository extends InMemoryUserStateRepository {
    var findCalls: Int = 0
    override def find(userId: models.UserId): Option[UserState] = { findCalls += 1; super.find(userId) }
  }

  // Read once (CLAUDE.md): a request's actions judge and stamp by ONE instant, whichever branch they take.
  "Every action" should "read the clock once per request" in {
    val clock = new _root_.tools.MutableClock(specClock.instant()).movingEachReadBy(java.time.Duration.ofDays(1))
    val users = new InMemoryUserRepository; users.upsert(testUser("u1"))
    val ctl = new UserStateController(Helpers.stubControllerComponents(), new InMemoryUserStateRepository, users, clock)
    def signedIn(method: String, path: String) = FakeRequest(method, path).withSession("userId" -> "u1")
    Seq[(String, () => Any)](
      "get"        -> (() => status(ctl.get()(signedIn("GET", "/api/me/state")))),
      "hide"       -> (() => status(ctl.hideFilm("pl", "Diuna")(signedIn("PUT", "/api/me/pl/hidden-films/Diuna")))),
      "putAbsent"  -> (() => status(ctl.put()(signedIn("PUT", "/api/me/state").withBody(Json.obj())))),
      "putLanguage" -> (() => status(ctl.put()(signedIn("PUT", "/api/me/state").withBody(Json.obj("language" -> "pl")))))
    ).foreach { case (action, run) =>
      val before = clock.readCount
      run()
      withClue(s"$action: ")(clock.readCount - before shouldBe 1)
    }
  }

  // ── GET /api/me/state ─────────────────────────────────────────────────────

  "GET /api/me/state" should "401 anonymous requests" in {
    val (ctl, _, _) = fixture()
    val result   = ctl.get()(FakeRequest("GET", "/api/me/state"))
    status(result) shouldBe UNAUTHORIZED
  }

  // Regression: before 2026-09-20 this controller trusted the session
  // cookie's bare `userId` claim directly, so a session `/api/me` had
  // already rejected — user row deleted, or session revoked — could still
  // read and write this endpoint's state indefinitely. Routing through
  // `SignedInUser` (`signedInUserId`) closes that gap; these two prove it.
  it should "401 a session whose user row no longer exists" in {
    val (ctl, _, _) = fixture()
    val result = ctl.get()(FakeRequest("GET", "/api/me/state").withSession("userId" -> "ghost"))
    status(result) shouldBe UNAUTHORIZED
  }

  it should "401 a session revoked since it was issued (sessionVersion mismatch)" in {
    val (ctl, _, userRepository) = fixture()
    userRepository.upsert(userRepository.findById(UserId("u1")).value.copy(sessionVersion = 1))
    // The session itself still names sessionVersion 0 — as if issued before
    // the revoking "sign out everywhere" call bumped the row to 1.
    val request = FakeRequest("GET", "/api/me/state").withSession("userId" -> "u1", "sessionVersion" -> "0")
    status(ctl.get()(request)) shouldBe UNAUTHORIZED
  }

  // This endpoint holds one person's hidden films and disabled cinemas, and it
  // used to carry no `Cache-Control` at all — a response with none is
  // HEURISTICALLY cacheable, so nothing but luck kept a copy out of a browser or
  // a proxy. It matters more now than it did: the HTML pages stopped rendering
  // anybody, which makes these endpoints the entire per-user surface.
  it should "forbid anything keeping a copy of one person's state" in {
    val (ctl, _, userRepository) = fixture()
    userRepository.upsert(testUser("alice"))
    val result = ctl.get()(FakeRequest("GET", "/api/me/state").withSession("userId" -> "alice"))

    status(result) shouldBe OK
    header("Cache-Control", result).value shouldBe PerUserResponse.CacheControl
  }

  it should "return an empty state for a user with no stored row" in {
    val (ctl, _, userRepository) = fixture()
    userRepository.upsert(testUser("newbie"))
    val request  = FakeRequest("GET", "/api/me/state").withSession("userId" -> "newbie")
    val result   = ctl.get()(request)
    status(result)              shouldBe OK
    contentAsJson(result)       shouldBe Json.obj(
      "hiddenFilms"         -> Json.arr(),
      "disabledCinemas"     -> Json.arr(),
      "language"            -> JsNull
    )
  }

  it should "return the stored state sorted (deterministic wire format)" in {
    val stored = UserState(
      userId          = UserId("u1"),
      hiddenFilms     = Set("Madagaskar", "ABC"),
      disabledCinemas = Set("Kino Apollo"),
      updatedAt       = Instant.parse("2026-05-19T12:00:00Z")
    )
    val (ctl, _, _) = fixture(Some(stored))
    val result   = getState(ctl)

    status(result) shouldBe OK
    val js = contentAsJson(result)
    (js \ "hiddenFilms").as[Seq[String]]     shouldBe Seq("ABC", "Madagaskar")
  }

  it should "return a stored language pick" in {
    val stored = UserState(UserId("u1"), Set.empty, Set.empty, specClock.instant(), language = Some("de"))
    val (ctl, _, _) = fixture(Some(stored))
    val result   = getState(ctl)

    status(result) shouldBe OK
    (contentAsJson(result) \ "language").as[String] shouldBe "de"
  }

  // ── GET /api/me/:country/hidden-films ─────────────────────────────────────
  // Per-country: `hiddenFilmsByCountry`, NOT the legacy global `hiddenFilms`
  // field `get()`/`put()` still serve — a title is not globally unique across
  // countries the way a cinema display name is.

  private def storedFor(country: String, films: String*): UserState =
    UserState(UserId("u1"), Set.empty, Set.empty, Instant.parse("2026-05-19T12:00:00Z"), Map(country -> films.toSet))

  /** Calls `hiddenFilms(country)` against a request built for that same
   *  country's path, so a test only ever names the country once. */
  private def callHiddenFilms(
    ctl:     UserStateController,
    userId:  String = "u1",
    country: String = "pl",
    headers: (String, String)*
  ) =
    ctl.hiddenFilms(country)(
      FakeRequest("GET", s"/api/me/$country/hidden-films").withSession("userId" -> userId).withHeaders(headers*)
    )

  // A store that could not be READ used to answer as though the user had no state: 200,
  // an empty list, and a validator the client caches — so a Mongo blip told the app
  // "nothing is hidden".
  "GET /api/me/state and /api/me/:country/hidden-films" should "503 when the state cannot be read, never serve it as empty" in {
    val (ctl, _, _) = fixture(stateRepository = new services.users.FailingReadUserStateRepository)
    status(ctl.get()(FakeRequest("GET", "/api/me/state").withSession("userId" -> "u1"))) shouldBe SERVICE_UNAVAILABLE
    val hidden = callHiddenFilms(ctl)
    status(hidden) shouldBe SERVICE_UNAVAILABLE
    header("ETag", hidden) shouldBe None
  }

  // The session's user row could not be READ: not "signed out" (a 401 the apps act on), and
  // not the framework's bare 500 without the per-user Cache-Control — a 503 to retry.
  "every /api/me state endpoint" should "503, marked per-user, when the signed-in user cannot be looked up" in {
    val (ctl, states, users) = fixture(userRepository = new services.users.FailingReadUserRepository)
    def signedIn(method: String, path: String) = FakeRequest(method, path).withSession("userId" -> "u1")
    Seq(
      "get"          -> ctl.get()(signedIn("GET", "/api/me/state")),
      "hiddenFilms"  -> ctl.hiddenFilms("pl")(signedIn("GET", "/api/me/pl/hidden-films")),
      "hideFilm"     -> ctl.hideFilm("pl", "Diuna")(signedIn("PUT", "/api/me/pl/hidden-films/Diuna")),
      "unhideFilm"   -> ctl.unhideFilm("pl", "Diuna")(signedIn("DELETE", "/api/me/pl/hidden-films/Diuna")),
      "clear"        -> ctl.clearHiddenFilms("pl")(signedIn("DELETE", "/api/me/pl/hidden-films")),
      "put"          -> ctl.put()(signedIn("PUT", "/api/me/state").withBody(Json.obj("language" -> "pl"))),
      "deleteAccount"-> accountController(states, users).deleteAccount()(signedIn("DELETE", "/api/me"))
    ).foreach { case (action, result) =>
      withClue(s"$action: ") {
        status(result) shouldBe SERVICE_UNAVAILABLE
        header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
      }
    }
  }

  "GET /api/me/:country/hidden-films" should "401 anonymous requests" in {
    val (ctl, _, _) = fixture()
    val result = ctl.hiddenFilms("pl")(FakeRequest("GET", "/api/me/pl/hidden-films"))
    status(result) shouldBe UNAUTHORIZED
  }

  it should "400 an unrecognised country code" in {
    val (ctl, _, _) = fixture()
    val result = callHiddenFilms(ctl, country = "xx")
    status(result) shouldBe BAD_REQUEST
  }

  it should "forbid anything keeping a copy of one person's state" in {
    val (ctl, _, userRepository) = fixture()
    userRepository.upsert(testUser("alice"))
    val result = callHiddenFilms(ctl, userId = "alice")
    header("Cache-Control", result).value shouldBe PerUserResponse.CacheControl
  }

  it should "return only THIS country's hidden films — no disabledCinemas key, no other country's titles" in {
    val stored = UserState(UserId("u1"), Set.empty, Set("Kino Apollo"), Instant.parse("2026-05-19T12:00:00Z"),
      Map("pl" -> Set("Madagaskar"), "us" -> Set("Sing")))
    val (ctl, _, _) = fixture(Some(stored))
    val result = callHiddenFilms(ctl, country = "pl")

    status(result) shouldBe OK
    val js = contentAsJson(result)
    (js \ "hiddenFilms").as[Seq[String]] shouldBe Seq("Madagaskar")
    (js \ "disabledCinemas").toOption    shouldBe empty
  }

  it should "return an empty list for a country the user has no bucket for yet" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = callHiddenFilms(ctl, country = "us")
    status(result) shouldBe OK
    (contentAsJson(result) \ "hiddenFilms").as[Seq[String]] shouldBe empty
  }

  it should "carry an ETag and a Last-Modified header on a 200" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = callHiddenFilms(ctl)

    status(result) shouldBe OK
    header("ETag", result)         shouldBe defined
    header("Last-Modified", result) shouldBe Some("Tue, 19 May 2026 12:00:00 GMT")
  }

  it should "304 when If-None-Match already holds the current ETag" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val first = callHiddenFilms(ctl)
    val etag  = header("ETag", first).value

    val second = callHiddenFilms(ctl, headers = Seq("If-None-Match" -> etag)*)
    status(second) shouldBe NOT_MODIFIED
    // A 304 still carries the validators — a client refreshing its cached
    // copy's freshness needs the (unchanged) Last-Modified back too.
    header("ETag", second).value shouldBe etag
  }

  // Matched the way every other conditional response here matches it
  // (`ConditionalResponse.offersValidator`): a list, a weak tag, or `*`.
  it should "304 an If-None-Match of `*` or a list naming the current ETag, weak or strong" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val etag = header("ETag", callHiddenFilms(ctl)).value
    Seq("*", s""""0000000000000000", $etag""", s"W/$etag").foreach { offered =>
      withClue(s"If-None-Match: $offered — ") {
        status(callHiddenFilms(ctl, headers = Seq("If-None-Match" -> offered)*)) shouldBe NOT_MODIFIED
      }
    }
  }

  it should "200 with a fresh body when THIS country's hiddenFilms changed since the client's ETag" in {
    val stored = storedFor("pl", "Madagaskar")
    val (ctl, repository, _) = fixture(Some(stored))
    val first = callHiddenFilms(ctl)
    val staleEtag = header("ETag", first).value

    repository.upsert(stored.copy(
      hiddenFilmsByCountry = Map("pl" -> Set("Madagaskar", "Sing")),
      updatedAt             = Instant.parse("2026-05-20T09:00:00Z")))
    val second = callHiddenFilms(ctl, headers = Seq("If-None-Match" -> staleEtag)*)
    status(second) shouldBe OK
    (contentAsJson(second) \ "hiddenFilms").as[Seq[String]] shouldBe Seq("Madagaskar", "Sing")
  }

  it should "304 on a still-current If-Modified-Since when the client sent no If-None-Match" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = callHiddenFilms(ctl, headers = Seq("If-Modified-Since" -> "Tue, 19 May 2026 12:00:00 GMT")*)
    status(result) shouldBe NOT_MODIFIED
  }

  // If-None-Match takes precedence over If-Modified-Since per RFC 7232 §3.3 —
  // load-bearing here because `updatedAt` is the whole DOCUMENT's timestamp
  // (shared across every country's bucket plus the legacy fields), so a
  // stale If-Modified-Since alone is not proof THIS country's list is
  // unchanged.
  it should "ignore a stale If-Modified-Since when If-None-Match already proves the content is current" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val first = callHiddenFilms(ctl)
    val etag  = header("ETag", first).value

    val result = callHiddenFilms(ctl, headers = Seq(
      "If-None-Match"     -> etag,
      "If-Modified-Since" -> "Mon, 01 Jan 2001 00:00:00 GMT"
    )*)
    status(result) shouldBe NOT_MODIFIED
  }

  // ── concurrent writes for one user ───────────────────────────────────────
  //
  // A per-title hidden-films write is ONE atomic store operation, not a
  // read-modify-write of the row — so overlapping requests (another tab, the
  // app) each land, and each answers with what the store holds right after it.
  // The Mongo side of the same guarantee: HiddenFilmsConcurrentWritesIntegrationSpec.

  "a hidden-films write" should "not lose any of many parallel hides for one user" in {
    val (ctl, repository, _) = fixture(Some(storedFor("de", "Der Film")))
    val titles = (1 to 64).map(i => s"Film $i")
    SpecPool.using(16) { pool =>
      val results = titles.map(t => pool.submit(() =>
        status(ctl.hideFilm("pl", t)(FakeRequest("PUT", "/api/me/pl/hidden-films/x").withSession("userId" -> "u1")))))
      results.map(_.get).distinct shouldBe Seq(OK)
    }

    val stored = repository.find(UserId("u1")).value.hiddenFilmsByCountry
    stored("pl") shouldBe titles.toSet
    stored("de") shouldBe Set("Der Film") // another country's bucket, untouched
  }

  it should "answer with the bucket as actually stored, including a write that landed alongside it" in {
    val alongside = new InMemoryUserStateRepository {
      override def changeHiddenFilms(userId: models.UserId, country: String, change: HiddenFilmsChange, now: Instant): Option[UserState] = {
        super.changeHiddenFilms(userId, country, HiddenFilmsChange.Hide("Other Tab", UserStateController.MaxHiddenPerCountry), now)
        super.changeHiddenFilms(userId, country, change, now)
      }
    }
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")), stateRepository = alongside)

    val result = ctl.hideFilm("pl", "Sing")(FakeRequest("PUT", "/api/me/pl/hidden-films/Sing").withSession("userId" -> "u1"))
    (contentAsJson(result) \ "hiddenFilms").as[Seq[String]] shouldBe Seq("Madagaskar", "Other Tab", "Sing")
  }

  it should "bump updatedAt past the stored one even within the same millisecond" in {
    val stamp = specClock.instant().plusSeconds(3600).truncatedTo(java.time.temporal.ChronoUnit.MILLIS) // "now" is behind the row: only the +1ms rule can move it
    val (ctl, repository, _) = fixture(Some(storedFor("pl", "Madagaskar").copy(updatedAt = stamp)))
    val result = ctl.unhideFilm("pl", "Never Hidden")(FakeRequest("DELETE", "/api/me/pl/hidden-films/x").withSession("userId" -> "u1"))

    repository.find(UserId("u1")).value.updatedAt shouldBe stamp.plusMillis(1)
    header("Last-Modified", result).value shouldBe ConditionalResponse.httpDate(stamp.plusMillis(1))
  }

  it should "503 when the store could not write at all" in {
    val failing = new InMemoryUserStateRepository {
      override def changeHiddenFilms(userId: models.UserId, country: String, change: HiddenFilmsChange, now: Instant): Option[UserState] = None
    }
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")), stateRepository = failing)
    status(ctl.hideFilm("pl", "Sing")(FakeRequest("PUT", "/api/me/pl/hidden-films/Sing").withSession("userId" -> "u1"))) shouldBe SERVICE_UNAVAILABLE
  }

  "UserState.nextUpdatedAt" should "move the version even when two writes share a millisecond" in {
    val read = Instant.parse("2026-05-19T12:00:00.123Z")
    UserState.nextUpdatedAt(Some(read), now = Instant.parse("2026-05-19T12:00:00.123456Z")) shouldBe
      Instant.parse("2026-05-19T12:00:00.124Z")
    UserState.nextUpdatedAt(Some(read), now = Instant.parse("2026-05-19T12:00:05.5Z")) shouldBe
      Instant.parse("2026-05-19T12:00:05.500Z")
    UserState.nextUpdatedAt(None, now = Instant.parse("2026-05-19T12:00:00.123456Z")) shouldBe
      Instant.parse("2026-05-19T12:00:00.123Z")
  }

  "a language PUT /api/me/state" should "not erase, nor be erased by, per-title hides racing it" in {
    val (ctl, repository, _) = fixture()
    val titles = (1 to 32).map(i => s"Film $i")
    SpecPool.using(16) { pool =>
      val writes = titles.flatMap(t => Seq(
        pool.submit(() => status(ctl.hideFilm("pl", t)(FakeRequest("PUT", "/api/me/pl/hidden-films/x").withSession("userId" -> "u1")))),
        pool.submit(() => status(ctl.put()(FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1")
          .withBody(Json.obj("language" -> "en")))))))
      writes.map(_.get).distinct shouldBe Seq(OK)
    }

    val stored = repository.find(UserId("u1")).value
    stored.hiddenFilmsByCountry("pl") shouldBe titles.toSet
    stored.language shouldBe Some("en")
  }

  it should "503 when the store could not write at all" in {
    val failing = new InMemoryUserStateRepository {
      override def setLanguage(userId: models.UserId, language: Option[String], now: Instant): Option[UserState] = None
    }
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")), stateRepository = failing)
    val result = ctl.put()(FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1").withBody(Json.obj("language" -> "en")))
    status(result) shouldBe SERVICE_UNAVAILABLE
  }

  // ── GET /api/me/:country/hidden-films — If-Modified-Since, from storage ──
  //
  // A pod's change-time cache once answered If-Modified-Since without reading
  // storage. It could 304 another pod's write until its change stream caught
  // up, and it almost never answered at all (every client sends If-None-Match
  // beside it, and `Last-Modified`'s whole seconds sit before a millisecond
  // `updatedAt`), so it went: one read decides, every time.

  "GET /api/me/:country/hidden-films with only If-Modified-Since" should "304 from one storage read when the row has not changed since" in {
    val countingRepo = new CountingUserStateRepository
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")), stateRepository = countingRepo)

    val result = callHiddenFilms(ctl, headers = Seq("If-Modified-Since" -> "Wed, 20 May 2026 00:00:00 GMT")*)

    status(result)         shouldBe NOT_MODIFIED
    countingRepo.findCalls shouldBe 1
  }

  it should "200 with the current list when the row changed after it" in {
    val countingRepo = new CountingUserStateRepository
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")), stateRepository = countingRepo)

    val result = callHiddenFilms(ctl, headers = Seq("If-Modified-Since" -> "Mon, 18 May 2026 00:00:00 GMT")*)

    status(result)                                       shouldBe OK
    (contentAsJson(result) \ "hiddenFilms").as[Seq[String]] shouldBe Seq("Madagaskar")
    countingRepo.findCalls                               shouldBe 1
  }

  // `Last-Modified` carries whole seconds and `updatedAt` milliseconds: compared
  // at full precision, the client's own `Last-Modified` handed back was always
  // "before" the row it named, and a 304 for If-Modified-Since alone never came.
  it should "304 the Last-Modified it answered, for a row stamped mid-second" in {
    val stored = storedFor("pl", "Madagaskar").copy(updatedAt = Instant.parse("2026-05-19T12:00:00.500Z"))
    val (ctl, _, _) = fixture(Some(stored))
    val lastModified = header("Last-Modified", callHiddenFilms(ctl)).value
    lastModified shouldBe "Tue, 19 May 2026 12:00:00 GMT"

    status(callHiddenFilms(ctl, headers = Seq("If-Modified-Since" -> lastModified)*)) shouldBe NOT_MODIFIED
  }

  // ── PUT/DELETE /api/me/:country/hidden-films(/:title) ────────────────────

  /** The answer, and the stored bucket of Poland, hold "Madagaskar" alone; the US one keeps the "Sing" it had. */
  private def shouldHideMadagaskarInPolandAlone(result: scala.concurrent.Future[play.api.mvc.Result], repository: InMemoryUserStateRepository): Unit = {
    status(result) shouldBe OK
    (contentAsJson(result) \ "hiddenFilms").as[Seq[String]] shouldBe Seq("Madagaskar")
    hiddenAfter(repository, "pl") shouldBe Set("Madagaskar")
    hiddenAfter(repository, "us") shouldBe Set("Sing") // untouched
    ()
  }

  "PUT /api/me/:country/hidden-films/:title" should "401 anonymous requests" in {
    val (ctl, _, _) = fixture()
    status(ctl.hideFilm("pl", "Sing")(FakeRequest("PUT", "/api/me/pl/hidden-films/Sing"))) shouldBe UNAUTHORIZED
  }

  it should "400 an unrecognised country code" in {
    val (ctl, _, _) = fixture()
    val result = ctl.hideFilm("xx", "Sing")(FakeRequest("PUT", "/api/me/xx/hidden-films/Sing").withSession("userId" -> "u1"))
    status(result) shouldBe BAD_REQUEST
  }

  it should "add the title to that country's bucket, leaving other countries untouched" in {
    val stored = UserState(UserId("u1"), Set.empty, Set.empty, specClock.instant(), Map("us" -> Set("Sing")))
    val (ctl, repository, _) = fixture(Some(stored))
    val result = ctl.hideFilm("pl", "Madagaskar")(FakeRequest("PUT", "/api/me/pl/hidden-films/Madagaskar").withSession("userId" -> "u1"))

    shouldHideMadagaskarInPolandAlone(result, repository)
  }

  it should "be idempotent — hiding an already-hidden title changes nothing" in {
    val (ctl, repository, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = ctl.hideFilm("pl", "Madagaskar")(FakeRequest("PUT", "/api/me/pl/hidden-films/Madagaskar").withSession("userId" -> "u1"))

    status(result) shouldBe OK
    repository.find(UserId("u1")).value.hiddenFilmsByCountry("pl") shouldBe Set("Madagaskar")
  }

  it should "carry fresh ETag/Last-Modified so the client needn't re-GET" in {
    val (ctl, _, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = ctl.hideFilm("pl", "Sing")(FakeRequest("PUT", "/api/me/pl/hidden-films/Sing").withSession("userId" -> "u1"))
    header("ETag", result)          shouldBe defined
    header("Last-Modified", result) shouldBe defined
  }

  "DELETE /api/me/:country/hidden-films/:title" should "401 anonymous requests" in {
    val (ctl, _, _) = fixture()
    status(ctl.unhideFilm("pl", "Sing")(FakeRequest("DELETE", "/api/me/pl/hidden-films/Sing"))) shouldBe UNAUTHORIZED
  }

  it should "400 an unrecognised country code" in {
    val (ctl, _, _) = fixture()
    val result = ctl.unhideFilm("xx", "Sing")(FakeRequest("DELETE", "/api/me/xx/hidden-films/Sing").withSession("userId" -> "u1"))
    status(result) shouldBe BAD_REQUEST
  }

  it should "remove the title from that country's bucket, leaving other countries untouched" in {
    val stored = UserState(UserId("u1"), Set.empty, Set.empty, specClock.instant(), hiddenInPlAndUs)
    val (ctl, repository, _) = fixture(Some(stored))
    val result = ctl.unhideFilm("pl", "Sing")(FakeRequest("DELETE", "/api/me/pl/hidden-films/Sing").withSession("userId" -> "u1"))

    shouldHideMadagaskarInPolandAlone(result, repository)
  }

  it should "be idempotent — unhiding a title that isn't hidden changes nothing" in {
    val (ctl, repository, _) = fixture(Some(storedFor("pl", "Madagaskar")))
    val result = ctl.unhideFilm("pl", "Never Hidden")(FakeRequest("DELETE", "/api/me/pl/hidden-films/Never%20Hidden").withSession("userId" -> "u1"))

    status(result) shouldBe OK
    repository.find(UserId("u1")).value.hiddenFilmsByCountry("pl") shouldBe Set("Madagaskar")
  }

  "DELETE /api/me/:country/hidden-films" should "401 anonymous requests" in {
    val (ctl, _, _) = fixture()
    status(ctl.clearHiddenFilms("pl")(FakeRequest("DELETE", "/api/me/pl/hidden-films"))) shouldBe UNAUTHORIZED
  }

  it should "400 an unrecognised country code" in {
    val (ctl, _, _) = fixture()
    val result = ctl.clearHiddenFilms("xx")(FakeRequest("DELETE", "/api/me/xx/hidden-films").withSession("userId" -> "u1"))
    status(result) shouldBe BAD_REQUEST
  }

  it should "empty only THAT country's bucket, leaving other countries untouched" in {
    val stored = UserState(UserId("u1"), Set.empty, Set.empty, specClock.instant(), hiddenInPlAndUs)
    val (ctl, repository, _) = fixture(Some(stored))
    val result = ctl.clearHiddenFilms("pl")(FakeRequest("DELETE", "/api/me/pl/hidden-films").withSession("userId" -> "u1"))

    status(result) shouldBe OK
    (contentAsJson(result) \ "hiddenFilms").as[Seq[String]] shouldBe empty
    val stateAfter = repository.find(UserId("u1")).value
    stateAfter.hiddenFilmsByCountry("pl") shouldBe empty
    stateAfter.hiddenFilmsByCountry("us") shouldBe Set("Sing") // untouched
  }

  it should "be harmless for a user with no row at all yet" in {
    val (ctl, repository, _) = fixture()
    val result = ctl.clearHiddenFilms("pl")(FakeRequest("DELETE", "/api/me/pl/hidden-films").withSession("userId" -> "u1"))
    status(result) shouldBe OK
    repository.find(UserId("u1")).value.hiddenFilmsByCountry.getOrElse("pl", Set.empty) shouldBe empty
  }

  // ── PUT /api/me/state ─────────────────────────────────────────────────────

  "PUT /api/me/state" should "401 anonymous requests without writing anything" in {
    val (ctl, repository, _) = fixture()
    val request = FakeRequest("PUT", "/api/me/state")
      .withBody(Json.obj("hiddenFilms" -> Json.arr("X")))
      .withHeaders("Content-Type" -> "application/json")
    val result = ctl.put()(request)
    status(result)              shouldBe UNAUTHORIZED
    repository.find(UserId("anyone"))         shouldBe empty
  }

  // The sets' half of this PUT is retired: every client since 2.0.9 (and the
  // web) sends `{"language": …}` alone. An ancient app build may still send its
  // hiddenFilms/disabledCinemas alongside — its language must still land, and
  // the sets it carries must not be written.
  it should "save the language a legacy body carries, writing neither set it also sends" in {
    val initial = UserState(UserId("u1"), Set("OLD HIDE"), Set("OLD CINEMA"), specClock.instant())
    val (ctl, repository, _) = fixture(Some(initial))
    val request = FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1")
      .withBody(Json.obj("language" -> "en", "hiddenFilms" -> Json.arr("New Hide"), "disabledCinemas" -> Json.arr()))

    status(ctl.put()(request)) shouldBe OK
    val stored = repository.find(UserId("u1")).value
    stored.language        shouldBe Some("en")
    stored.hiddenFilms     shouldBe Set("OLD HIDE")
    stored.disabledCinemas shouldBe Set("OLD CINEMA")
  }

  it should "ignore a malformed or oversized set rather than refuse the language beside it" in {
    val (ctl, repository, _) = fixture()
    def put(body: play.api.libs.json.JsObject) =
      status(ctl.put()(FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1").withBody(body)))

    put(Json.obj("language" -> "de", "hiddenFilms" -> "not-an-array")) shouldBe OK
    repository.find(UserId("u1")).value.language shouldBe Some("de")
    put(Json.obj("language" -> "es", "disabledCinemas" -> (0 to UserStateController.MaxHiddenPerCountry).map(i => s"Kino $i"))) shouldBe OK
    repository.find(UserId("u1")).value.language shouldBe Some("es")
    repository.find(UserId("u1")).value.disabledCinemas shouldBe empty
  }

  it should "write nothing for a body that carries no language, answering with the stored state" in {
    val initial = UserState(UserId("u1"), Set("H"), Set("C"), specClock.instant(), language = Some("de"))
    val (ctl, repository, _) = fixture(Some(initial))
    val result = ctl.put()(FakeRequest("PUT", "/api/me/state").withSession("userId" -> "u1")
      .withBody(Json.obj("hiddenFilms" -> Json.arr("X"))))

    status(result) shouldBe OK
    contentAsJson(result) shouldBe UserStateController.toJson(initial)
    repository.find(UserId("u1")).value shouldBe initial
  }

  it should "set a language pick" in {
    val (ctl, repository, _) = fixture()
    status(putState(ctl, Json.obj("language" -> "es"))) shouldBe OK
    repository.find(UserId("u1")).value.language shouldBe Some("es")
  }

  private def inGerman: UserState = UserState(UserId("u1"), Set.empty, Set.empty, specClock.instant(), language = Some("de"))

  it should "preserve a stored language the body omits" in {
    val (ctl, repository, _) = fixture(Some(inGerman))
    status(putState(ctl, Json.obj("hiddenFilms" -> Json.arr("X")))) shouldBe OK
    repository.find(UserId("u1")).value.language shouldBe Some("de")
  }

  it should "clear a stored language when the body sends it as explicit null" in {
    val (ctl, repository, _) = fixture(Some(inGerman))
    status(putState(ctl, Json.obj("language" -> JsNull))) shouldBe OK
    repository.find(UserId("u1")).value.language shouldBe None
  }

  it should "400 an unsupported language code and not touch storage" in {
    val (ctl, repository, _) = fixture()
    val request = FakeRequest("PUT", "/api/me/state")
      .withSession("userId" -> "u1")
      .withBody(Json.obj("language" -> "fr"))
    val result = ctl.put()(request)
    status(result)                                     shouldBe BAD_REQUEST
    (contentAsJson(result) \ "error").as[String] should include ("language")
    repository.find(UserId("u1"))                              shouldBe empty
  }

  it should "echo the saved state in the response so the client confirms what landed" in {
    val (ctl, _, _) = fixture()
    val request = FakeRequest("PUT", "/api/me/state")
      .withSession("userId" -> "u1")
      .withBody(Json.obj("language" -> "pl"))
    val result = ctl.put()(request)

    (contentAsJson(result) \ "language").as[String] shouldBe "pl"
  }

  it should "400 a language that is not a string and not touch storage" in {
    val (ctl, repository, _) = fixture()
    val request = FakeRequest("PUT", "/api/me/state")
      .withSession("userId" -> "u1")
      .withBody(Json.obj("language" -> Json.arr("en")))
    val result = ctl.put()(request)
    status(result)               shouldBe BAD_REQUEST
    (contentAsJson(result) \ "error").as[String] should include ("language")
    repository.find(UserId("u1"))              shouldBe empty
  }

  // ── DELETE /api/me ──────────────────────────────────────────────────────

  "DELETE /api/me" should "401 anonymous requests" in {
    val (_, states, users) = fixture()
    status(accountController(states, users).deleteAccount()(FakeRequest("DELETE", "/api/me"))) shouldBe UNAUTHORIZED
  }

  it should "remove the user + state rows AND clear the session" in {
    val initialState = UserState(UserId("u1"), Set("Conclave"), Set.empty, specClock.instant())
    // `fixture` already seeds "u1" (needed for the request itself to pass
    // `SignedInUser`) — this just confirms deletion actually removes it.
    val (_, stateRepository, userRepository) = fixture(Some(initialState))

    val request = FakeRequest("DELETE", "/api/me").withSession("userId" -> "u1", "extra" -> "leftover")
    val result  = accountController(stateRepository, userRepository).deleteAccount()(request)

    status(result)               shouldBe NO_CONTENT
    stateRepository.find(UserId("u1"))         shouldBe empty
    userRepository.findById(UserId("u1"))      shouldBe empty
    val sess = session(result)
    sess.get("userId")           shouldBe empty
    sess.get("extra")            shouldBe empty
  }

  it should "answer 503 and keep the session, not 204, when the store cannot delete" in {
    val (_, stateRepository, userRepository) = fixture(userRepository = new services.users.FailingDeleteUserRepository)
    // WebErrorLogRate counts this line: a visitor asked for their data to be deleted and it was not.
    var result: scala.concurrent.Future[play.api.mvc.Result] = null
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[AccountController].getName) {
      result = accountController(stateRepository, userRepository).deleteAccount()(FakeRequest("DELETE", "/api/me").withSession("userId" -> "u1"))
    }
    lines.map(_.takeWhile(_ != ':')) shouldBe Seq("Account deletion of u1 failed")

    status(result)                           shouldBe SERVICE_UNAVAILABLE
    header("Cache-Control", result)          shouldBe Some(PerUserResponse.CacheControl)
    header("Set-Cookie", result)             shouldBe None // the browser keeps its session cookie
  }
}
