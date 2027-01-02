package views

import scala.util.boundary
import java.util.concurrent.atomic.AtomicBoolean
import com.sun.net.httpserver.HttpExchange
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsArray, JsString, JsValue, Json}
import testsupport.TestMessages.given
import tools.{CdpPage, Chrome, TestHttpServer}

import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDateTime
import scala.collection.mutable
import scala.util.Random
import testsupport.RootUrls.given

/**
 * Model-based test of the web client's hidden-films + language sync
 * (`hidden-films-sync.js`'s `bootMergeFromServer` / `_writeHiddenFilms` /
 * `reconcileLanguage`), in real Chrome: seeded random sequences of what a
 * visitor, the network and the account's other devices do, checked against
 * the sync's invariants. The same alphabet and invariants run against Android
 * (`StateSyncModelTest`) and iOS (`StateSyncModelTests`).
 *
 * THE ALPHABET: switch country (navigate to the other country's page), hide, a
 * hide the server refuses for good (a title over its length bound), unhide, clear, login, logout, resume (a page load — the reconcile; the
 * server answers 304 or 200 by its own content validator), another device
 * hiding / unhiding a title, the network going down, the network coming back
 * (reconnect + reload), a local language pick, another device's language pick —
 * plus two the apps need not model, since their queue sends one write at a
 * time: a lagging network, and a clear followed at once by a hide.
 *
 * THE INVARIANTS:
 *  1. No title crosses countries: a title hidden in one country never reaches
 *     another country's server bucket, nor the list another country's page
 *     works from (both checked after EVERY event).
 *  2. Convergence: once the network is up, signed in and every country's page
 *     has reconciled, each country's local list IS its server list, and the
 *     local language IS the account's.
 *  3. No op lost: an edit made while signed in reaches the server unless
 *     something later legitimately overrides it. Edits still owed at a logout
 *     are forgotten with the session, so their titles are unconstrained; the
 *     same holds for the last language pick made while signed in.
 *
 * The two countries are `uk` and `de` because they share ONE origin in
 * production (showtimes.cc/uk, /de), and so one `localStorage` — the case the
 * per-country local lists exist for. Each sequence runs on a fresh server
 * port, so a fresh origin and an empty `localStorage`.
 *
 * A failure prints the seed, the minimised sequence and the violation; pin the
 * sequence as a regression below.
 */
class HiddenFilmsSyncModelSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.SuiteConfiguration {
  import HiddenFilmsSyncModelSpec.*

  private var chrome: Option[Chrome] = None

  override def beforeAll(): Unit = chrome = Chrome.tryStart(harness.cdpBrowserBinary)
  override def afterAll(): Unit = chrome.foreach(_.close())

  private def withChrome(body: Chrome => Unit): Unit =
    chrome match {
      case Some(c) => body(c)
      case None    => cancel("Chrome not installed — skipping the sync model")
    }

  "the web hidden-films sync" should "keep its invariants over random event sequences" in withChrome { c =>
    Seeds.foreach { seed =>
      val events = SyncModel.generate(seed)
      SyncModel.violationOf(c, events).foreach { violation =>
        val minimal = SyncModel.minimise(c, events)
        fail(s"seed=$seed violates the sync model: ${SyncModel.violationOf(c, minimal).getOrElse("?")}\n" +
          s"minimised sequence (${minimal.size} of ${events.size} events):\n  ${minimal.mkString(",\n  ")}\n" +
          s"full-sequence violation: $violation")
      }
    }
  }

  // Pinned shapes of the historical bugs, so they run whatever the seeds
  // generate. A 304 answering for a list that mirrors ANOTHER country
  // (c37ad26e0, the per-country marker): the de list stayed on the uk page.
  it should "not keep another country's list on screen after a 304" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, Hide, SwitchCountry("de"), Hide, SwitchCountry("uk"))) shouldBe None
  }

  // Found by this model: a page loaded offline could not ask `/api/me`, took
  // itself for signed out, dropped every write the device still owed the
  // account and queued none of the edits made on it — so the next signed-in
  // load's union resurrected what had been cleared.
  it should "keep what a page that could not confirm the session owes the account" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, Hide, NetworkDown, Resume, Clear)) shouldBe None
  }

  // Found by this model: a first sync's union ignored the writes still owed —
  // here, made offline on a country never synced this session — so the union
  // brought back what a queued clear removed, and the clear's late replay then
  // wiped the hide queued after it.
  it should "play owed writes over a first sync's union, in order" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, RemoteHide("de"), NetworkDown, SwitchCountry("de"), Clear, Hide, Reconnect)) shouldBe None
  }

  // Found by this model: a language pick whose push failed was never retried,
  // and the next load adopted the account's older pick over it.
  it should "push a language pick made offline instead of adopting the account's older one" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, NetworkDown, RemoteLanguage("en"), PickLanguage("es"))) shouldBe None
  }

  // Found by this model: an anonymous visitor's /uk hide, still in the one
  // per-origin list on /de, was unioned into the /de account at a sign-in there
  // — and sat in the list the /de page filtered and counted by.
  it should "not union one country's anonymous hides into another country's account" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Hide, SwitchCountry("de"))) shouldBe None
  }

  // Found by this model while fixing the one above: a pick made offline by a
  // visitor who was NOT signed in was owed to the account they signed into
  // next, and pushed over its newer pick.
  it should "not push an offline signed-out visitor's pick into the account they sign into" in withChrome { c =>
    SyncModel.violationOf(c, Seq(NetworkDown, SwitchCountry("de"), PickLanguage("de"), RemoteLanguage("es"))) shouldBe None
  }

  // Found by this model: every write was its own concurrent fetch, so a clear
  // held up on the wire landed AFTER the hide sent just behind it, and wiped it.
  it should "land a clear and a quick hide on the server in the order they were made" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, Hide, Lag, ClearThenHide)) shouldBe None
  }

  // A hide refused for good (400) is dropped rather than owed: the next load
  // takes the server's list, and the edits behind it still land. The apps kept
  // it queued forever (b026295fd); this pins the web to the same verdict.
  it should "drop a hide the server refuses for good, and still land the edits behind it" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, HideRefused, Hide, Resume)) shouldBe None
  }

  it should "resend a write that failed offline" in withChrome { c =>
    SyncModel.violationOf(c, Seq(Login, Hide, NetworkDown, Unhide(0), Reconnect)) shouldBe None
  }
}

object HiddenFilmsSyncModelSpec {

  /** Each sequence costs a few seconds of real page loads. */
  private val Seeds  = 1L to 12L
  private val Length = 20

  /** Two countries that share one origin in production. */
  private val Countries = Seq("uk", "de")
  private val Languages = Seq("en", "de", "pl", "es")

  sealed trait SyncEvent
  final case class SwitchCountry(country: String)           extends SyncEvent
  case object Hide                                           extends SyncEvent
  /** A hide the server refuses for good: a title over its length bound. */
  case object HideRefused                                    extends SyncEvent
  final case class Unhide(pick: Int)                         extends SyncEvent
  case object Clear                                          extends SyncEvent
  case object Login                                          extends SyncEvent
  case object Logout                                         extends SyncEvent
  case object Resume                                         extends SyncEvent
  final case class RemoteHide(country: String)               extends SyncEvent
  final case class RemoteUnhide(country: String, pick: Int)  extends SyncEvent
  case object NetworkDown                                    extends SyncEvent
  case object Reconnect                                      extends SyncEvent
  final case class PickLanguage(language: String)            extends SyncEvent
  final case class RemoteLanguage(language: String)          extends SyncEvent
  /** The network starts to lag: a whole-bucket write takes longer to arrive than
   *  a per-title one, so a later request can overtake it. Until settling. */
  case object Lag                                            extends SyncEvent
  /** A clear and a hide in one quick run — the second made while the first is
   *  still on the wire. */
  case object ClearThenHide                                  extends SyncEvent

  object SyncModel {
    def generate(seed: Long): Seq[SyncEvent] = {
      val random = new Random(seed)
      def country() = Countries(random.nextInt(Countries.size))
      Seq.fill(Length) {
        random.nextInt(100) match {
          case n if n < 18 => Hide
          case n if n < 20 => HideRefused
          case n if n < 32 => Unhide(random.nextInt(8))
          case n if n < 36 => Clear
          case n if n < 46 => SwitchCountry(country())
          case n if n < 53 => Login
          case n if n < 58 => Logout
          case n if n < 66 => Resume
          case n if n < 71 => RemoteHide(country())
          case n if n < 74 => RemoteUnhide(country(), random.nextInt(8))
          case n if n < 81 => NetworkDown
          case n if n < 89 => Reconnect
          case n if n < 94 => PickLanguage(Languages(random.nextInt(Languages.size)))
          case n if n < 96 => RemoteLanguage(Languages(random.nextInt(Languages.size)))
          case n if n < 98 => Lag
          case _           => ClearThenHide
        }
      }
    }

    /** Greedily drop events while the sequence still violates the model. */
    def minimise(chrome: Chrome, events: Seq[SyncEvent]): Seq[SyncEvent] = {
      var current = events
      var shrunk  = true
      while shrunk do {
        shrunk = false
        current.indices.reverseIterator.find { i =>
          violationOf(chrome, current.patch(i, Nil, 1)).isDefined
        }.foreach { i => current = current.patch(i, Nil, 1); shrunk = true }
      }
      current
    }

    /** Run `events` then settle, in a fresh tab on a fresh origin; the first
     *  invariant broken, or None. */
    def violationOf(chrome: Chrome, events: Seq[SyncEvent]): Option[String] = {
      val account = new ModelAccountServer
      val server  = new TestHttpServer(Pages.routes, dynamicRoute = account.route, concurrent = true)
      try chrome.openPage(server.baseUrl + Pages.path(Countries.head)) { page =>
        new Run(page, account, server.baseUrl).play(events)
      } finally server.close()
    }
  }

  /** The two countries' listing pages, empty (the sync needs no films), with a
   *  sign-in provider so the page asks `/api/me` who is looking. */
  private object Pages {
    private val cities = Map(
      "uk" -> models.Country.UnitedKingdom.cities.head,
      "de" -> models.Country.Germany.cities.head)

    def path(country: String): String = s"/${cities(country).slug}/"

    private lazy val html: Map[String, String] = cities.map { case (country, city) =>
      country -> views.html.repertoire(Seq.empty, Seq.empty, Map.empty, devMode = false, minifier = tools.Minify,
        oauthProviders = Set("google"), renderedAt = LocalDateTime.of(2026, 6, 8, 0, 0))(using city, summon[play.api.i18n.Messages]).body
    }

    val routes: PartialFunction[String, String] = {
      case p if cities.exists { case (_, city) => p == s"/${city.slug}/" } =>
        html(cities.collectFirst { case (country, city) if p == s"/${city.slug}/" => country }.get)
    }
  }

  /** `UserStateController.MaxTitleLength`: a longer hide is refused for good (400). */
  private val MaxTitleLength = 500

  /** The account behind `/api/me`: per-country hidden-films buckets answering
   *  like `UserStateController` (content ETag, 304 on a match, every write
   *  echoing the set, a hide over [[MaxTitleLength]] refused with a 400), the legacy `/api/me/state` language, a session that is
   *  signed in or not, and a network that is up or not. */
  final class ModelAccountServer {
    private val buckets = mutable.Map.empty[String, Set[String]].withDefaultValue(Set.empty)
    private var language: Option[String] = None
    private val account = new tools.concurrent.SerialRunner // the account's one writer: a request is served whole, in turn
    val signedIn = new AtomicBoolean(false)
    val offline = new AtomicBoolean(false)
    val lagging = new AtomicBoolean(false)
    def bucket(country: String): Set[String] = account.run(buckets(country))
    def update(country: String)(f: Set[String] => Set[String]): Unit = account.run(buckets(country) = f(buckets(country)))
    def accountLanguage: Option[String] = account.run(language)
    def setAccountLanguage(l: String): Unit = account.run { language = Some(l) }

    private def etag(country: String): String =
      "\"" + Integer.toHexString(buckets(country).toSeq.sorted.mkString("|").hashCode) + "\""

    def route(exchange: HttpExchange): Boolean = {
      // In transit, before the account sees it: a lagging whole-bucket clear
      // arrives after whatever was sent just behind it.
      if lagging.get && exchange.getRequestMethod == "DELETE" && exchange.getRequestURI.getPath.endsWith("/hidden-films") then
        Thread.sleep(400)
      serve(exchange)
    }

    private def serve(exchange: HttpExchange): Boolean = account.run {
      val path   = exchange.getRequestURI.getPath
      val method = exchange.getRequestMethod
      val Bucket = "/api/me/([a-z]+)/hidden-films(?:/(.+))?".r
      def reply(status: Int, body: String = "", headers: Seq[(String, String)] = Nil): Boolean = {
        TestHttpServer.respond(exchange, status, body.getBytes(UTF_8), Some("application/json; charset=UTF-8"),
          ("Cache-Control" -> "no-store") +: headers)
      }
      def films(country: String): Boolean =
        reply(200, Json.stringify(Json.obj("hiddenFilms" -> buckets(country).toSeq.sorted)),
          Seq("ETag" -> etag(country)))

      if !path.startsWith("/api/me") then false
      else if offline.get then reply(503)
      else if !signedIn.get then reply(401, """{"error":"not logged in"}""")
      else (method, path) match {
        case ("GET", "/api/me") =>
          reply(200, """{"displayName":"Model","email":"model@example.com","avatarUrl":null,"provider":"google"}""")
        case ("GET", "/api/me/state") =>
          reply(200, Json.stringify(Json.obj("hiddenFilms" -> JsArray(), "disabledCinemas" -> JsArray(),
            "language" -> language)))
        case ("PUT", "/api/me/state") =>
          val body = Json.parse(new String(exchange.getRequestBody.readAllBytes(), UTF_8))
          (body \ "language").asOpt[String].foreach(l => language = Some(l))
          reply(200, Json.stringify(Json.obj("language" -> language)))
        case ("GET", Bucket(country, null)) =>
          if Option(exchange.getRequestHeaders.getFirst("If-None-Match")).contains(etag(country)) then
            reply(304, headers = Seq("ETag" -> etag(country)))
          else films(country)
        case ("PUT", Bucket(_, title)) if title != null && title.length > MaxTitleLength =>
          reply(400, s"""{"error":"title longer than $MaxTitleLength characters"}""")
        case ("PUT", Bucket(country, title)) if title != null    => buckets(country) = buckets(country) + title; films(country)
        case ("DELETE", Bucket(country, title)) if title != null => buckets(country) = buckets(country) - title; films(country)
        case ("DELETE", Bucket(country, null))                   => buckets(country) = Set.empty; films(country)
        case _                                                   => reply(404)
      }
    }
  }

  /** One sequence against one tab. */
  private final class Run(page: CdpPage, account: ModelAccountServer, base: String) {
    private var country  = Countries.head
    private var signedIn = false
    private var minted   = 0
    private val mustHave    = mutable.Map.empty[String, Set[String]].withDefaultValue(Set.empty)
    private val mustNotHave = mutable.Map.empty[String, Set[String]].withDefaultValue(Set.empty)
    private var expectedLanguage: Option[String] = None

    // Count this page's own requests from the moment each document starts, so
    // "nothing in flight" can be asked of the page itself (`__syncModel.idle()`).
    page.installScript("hidden-films/sync-model.js")

    private def load(): Unit = { page.navigate(base + Pages.path(country)); quiesce() }

    /** Nothing in flight and no debounced language push armed, held for six polls
     *  in a row — the page's reconcile chains its requests. Counted in the page and
     *  polled by `waitFor`, whose budget is the page's own time: this loop's
     *  wall-clock deadline charged a renderer frozen by a loaded machine to the page
     *  and failed "the page never went quiet" (a land's page check, 2026-10-27,
     *  24 suites' Chromes on one laptop; see `CdpWaitForSpec`). */
    private def quiesce(): Unit = {
      page.eval("window.__quietPolls = 0")
      page.waitFor("(window.__quietPolls = __syncModel.idle() ? (window.__quietPolls || 0) + 1 : 0) >= 6", pollMs = 25)
    }

    private def local: Seq[String] = Json.parse(page.evalString("JSON.stringify(getHidden())")).as[Seq[String]].sorted

    private def pending(c: String): Seq[(String, Option[String])] =
      Json.parse(page.evalString(s"JSON.stringify(_pendingHiddenFilms('$c'))")).as[Seq[Seq[JsValue]]]
        .map(op => op.head.as[String] -> op(1).asOpt[String])

    def play(events: Seq[SyncEvent]): Option[String] = boundary[Option[String]] {
      load()
      events.zipWithIndex.foreach { case (event, index) =>
        apply(event)
        quiesce()
        isolationViolation().foreach(v => boundary.break(Some(s"after event #$index $event: $v")))
      }
      settle()
    }

    private def apply(event: SyncEvent): Unit = event match {
      case SwitchCountry(c) => country = c; load()
      case Hide =>
        minted += 1
        val title = s"$country-$minted"
        hideFilm(title)
        if signedIn then expect(country, title, hidden = true)
      case HideRefused =>
        // The server never stores it, so it must end up nowhere.
        minted += 1
        val title = s"$country-$minted-" + "x" * MaxTitleLength
        hideFilm(title)
        expect(country, title, hidden = false)
      case Unhide(pick) => unhide(pick)
      case Clear => clear()
      case ClearThenHide =>
        apply(Clear)
        apply(Hide)
      case Lag => account.lagging.set(true)
      // Signing in or out is a round trip to the server on the web (the OAuth
      // redirect chain, the sign-out POST): offline, neither happens.
      case Login | Logout if account.offline.get => ()
      case Login =>
        account.signedIn.set(true); signedIn = true; load()
      case Logout =>
        forgetWhatTheAccountIsOwed()
        account.signedIn.set(false); signedIn = false; load()
      case Resume => load()
      case RemoteHide(c) =>
        minted += 1
        val title = s"$c-r$minted"
        account.update(c)(_ + title)
        // A clear this device still owes the account lands after it.
        if !pending(c).exists(_._2.isEmpty) then expect(c, title, hidden = true)
      case RemoteUnhide(c, pick) => remoteUnhide(c, pick)
      case NetworkDown => account.offline.set(true)
      case Reconnect   => account.offline.set(false); load()
      case PickLanguage(l) => pickLanguage(l)
      case RemoteLanguage(l) =>
        // A pick this device still owes the account is newer.
        val owed = expectedLanguage.exists(p => !account.accountLanguage.contains(p))
        account.setAccountLanguage(l)
        expectedLanguage = if owed then None else Some(l)
    }

    private def unhide(pick: Int): Unit = {
      val list = local
      if list.nonEmpty then {
        val title = list(pick % list.size)
        page.eval(s"restoreFilm(${JsString(title)})")
        if signedIn then expect(country, title, hidden = false)
      }
    }

    private def clear(): Unit = {
      val list = local
      page.eval("showAllFilms()")
      if signedIn then {
        mustNotHave(country) = mustNotHave(country) ++ list ++ mustHave(country)
        mustHave(country) = Set.empty
      }
    }

    /** What the account is still owed is forgotten with the session. */
    private def forgetWhatTheAccountIsOwed(): Unit =
      if signedIn then {
        Countries.foreach { c =>
          pending(c).foreach {
            case (_, Some(title)) => unconstrain(c, title)
            case (_, None)        => mustHave(c) = Set.empty; mustNotHave(c) = Set.empty
          }
        }
        if expectedLanguage.exists(l => !account.accountLanguage.contains(l)) then expectedLanguage = None
      }

    private def remoteUnhide(c: String, pick: Int): Unit = {
      val remote = account.bucket(c).toSeq.sorted
      if remote.nonEmpty then {
        val title = remote(pick % remote.size)
        account.update(c)(_ - title)
        // A first sync's union may legitimately bring it back.
        unconstrain(c, title)
      }
    }

    private def pickLanguage(l: String): Unit =
      // Picking the language already on screen changes nothing.
      if page.evalString("localStorage.getItem('kinowo_lang') || document.documentElement.lang") != l then {
        page.eval(s"onLanguageChange(${JsString(l)})")
        // Signed out, the account's own pick wins at the next login.
        expectedLanguage = if signedIn then Some(l) else None
      }

    /** The card button's own handler, on a card carrying the title. */
    private def hideFilm(title: String): Unit =
      page.eval(s"__syncModel.hideFilm(${JsString(title)})")

    private def expect(c: String, title: String, hidden: Boolean): Unit =
      if hidden then { mustHave(c) = mustHave(c) + title; mustNotHave(c) = mustNotHave(c) - title }
      else { mustNotHave(c) = mustNotHave(c) + title; mustHave(c) = mustHave(c) - title }

    private def unconstrain(c: String, title: String): Unit = {
      mustHave(c) = mustHave(c) - title
      mustNotHave(c) = mustNotHave(c) - title
    }

    private def foreign(c: String, titles: Iterable[String]): Seq[String] =
      titles.filterNot(_.startsWith(s"$c-")).toSeq.sorted

    /** Every event: no server bucket holds another country's title, and the list
     *  a country's page works from holds only that country's — signed in or not,
     *  online or not. */
    private def isolationViolation(): Option[String] = {
      Countries.collectFirst {
        case c if foreign(c, account.bucket(c)).nonEmpty =>
          s"server bucket '$c' holds another country's titles ${foreign(c, account.bucket(c))}"
      }.orElse {
        Option.when(foreign(country, local).nonEmpty)(
          s"the '$country' page shows another country's titles ${foreign(country, local)}")
      }
    }

    /** Network up, signed in, every country's page reconciled — twice, so a
     *  first sync's union pushes have landed — then compare, page by page. */
    private def settle(): Option[String] = boundary[Option[String]] {
      account.offline.set(false)
      account.lagging.set(false)
      load()
      if !signedIn then apply(Login)
      (1 to 2).foreach(_ => Countries.foreach(c => apply(SwitchCountry(c))))
      Countries.foreach { c =>
        apply(SwitchCountry(c))
        val list   = local.toSet
        val remote = account.bucket(c)
        val v =
          if foreign(c, list).nonEmpty then Some(s"after settling, the '$c' page shows another country's titles ${foreign(c, list)}")
          else if foreign(c, remote).nonEmpty then Some(s"after settling, server bucket '$c' holds ${foreign(c, remote)}")
          else if list != remote then Some(s"after settling, '$c' local ${list.toSeq.sorted} != server ${remote.toSeq.sorted}")
          else if (mustHave(c) -- remote).nonEmpty then Some(s"after settling, '$c' lost hides ${(mustHave(c) -- remote).toSeq.sorted}")
          else if (mustNotHave(c) intersect remote).nonEmpty then
            Some(s"after settling, '$c' resurrected unhidden ${(mustNotHave(c) intersect remote).toSeq.sorted}")
          else None
        if v.isDefined then boundary.break(v)
      }
      val localLanguage = page.eval("localStorage.getItem('kinowo_lang')").asOpt[String]
      account.accountLanguage.filterNot(localLanguage.contains).map(a =>
        s"after settling, local language $localLanguage != account's $a")
        .orElse(expectedLanguage.filterNot(account.accountLanguage.contains).map(e =>
          s"after settling, the account's language is ${account.accountLanguage}, expected the last pick $e"))
    }
  }
}
