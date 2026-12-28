package services.identity

import scala.compiletime.asMatchable

/**
 * Code newer than the oldest ref a tool may be pointed at, reached BY NAME. scripts/identity-slice and scripts/title-trace
 * drop this checkout's tool files (their TOOL_FILES, this one among them) into every ref they decide under — a deployed
 * worker's build, a bisect's first commit — so a tool file naming a member that ref lacks fails its compile, and with it
 * every `--ref` and `--bisect` reaching back past the member (`Listing.properTitle`, `TitleNormalizer.facts`,
 * 2026-10-17/18). Read through these, such a member is None where the ref has none; scripts/identity-slice-old-ref-test.sh
 * compiles both tools into refs from before them.
 */
@scala.annotation.nowarn("msg=unused import")
object OlderRefs {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // VoterFamily, in either package a ref keeps it: services.identity.agreement before 2026-11-20, services.identity since.
  import agreement.*
  import tools.OlderRefTypes.FilmIds.{RefImdbId, RefTmdbId}

  /** IMDb as a voting family (`F`: its `FamilySource`, in whichever package the ref keeps it) over `fetch`: its client,
   *  and beside it -- since 2026-11-20 -- IMDb's own search (`services.enrichment.ImdbSearch`), which an older ref's
   *  family reads off the client. By name: the family's package moved on 2026-11-18 (OlderRefsPackage). */
  def imdbFamily[F](fetch: tools.HttpFetch): F = {
    val family      = Seq("services.agreementasks.ImdbFamily", "services.identity.adapters.ImdbFamily")
      .flatMap(name => scala.util.Try(Class.forName(name)).toOption).head
    val constructor = family.getConstructors.maxBy(_.getParameterCount)
    val search      = Option.when(constructor.getParameterCount == 2)(
      Class.forName("services.enrichment.ImdbSearch").getConstructor(classOf[tools.HttpFetch]).newInstance(fetch))
    constructor.newInstance((Seq[AnyRef](new services.enrichment.ImdbClient(fetch)) ++ search.toSeq)*).asInstanceOf[F]
  }

  /** `fetch`, each reply it gives filed into `normalizer` (the ref's `TmdbNormalizer`): a `tools.ReplyTap` since
   *  2026-12-14, the normalizer's own `NormalizingHttpFetch` before, in whichever package the ref keeps it. By name: an
   *  older ref has no ReplyTap, a newer one no NormalizingHttpFetch. */
  def filing(fetch: tools.HttpFetch, normalizer: AnyRef): tools.HttpFetch = {
    val tap = Seq("tools.ReplyTap", "services.lookupfill.NormalizingHttpFetch", "services.identityadapters.NormalizingHttpFetch",
      "services.identity.adapters.NormalizingHttpFetch", "services.identity.NormalizingHttpFetch")
      .flatMap(name => scala.util.Try(Class.forName(name)).toOption).head
    tap.getConstructors.maxBy(_.getParameterCount).newInstance(fetch, normalizer).asInstanceOf[tools.HttpFetch]
  }

  /** The ref's `FamilyAnswerStore` (`S`, in whichever package it keeps it) over `docs`: beside its clock it takes the
   *  feed its filings are announced on since 2026-10-24 (0d8bbb076d), which has had no default since 2026-12-25; an older
   *  ref's takes the two alone. A feed of its own here, in whichever package the ref keeps `FiledAnswerFeed`. */
  def familyAnswerStore[S](docs: AnyRef, clock: java.time.Clock)(using store: scala.reflect.ClassTag[S]): S = {
    val constructor = store.runtimeClass.getConstructors.maxBy(_.getParameterCount)
    val feed        = Option.when(constructor.getParameterCount == 3)(filedAnswerFeed())
    constructor.newInstance((Seq(docs, clock) ++ feed)*).asInstanceOf[S]
  }

  private def filedAnswerFeed(): AnyRef = {
    val feed = Seq("services.tmdb.FiledAnswerFeed", "services.identityadapters.FiledAnswerFeed", "services.identity.adapters.FiledAnswerFeed")
      .flatMap(name => scala.util.Try(Class.forName(name)).toOption).head
    val kept = feed.getMethod("$lessinit$greater$default$1").invoke(null) // how many filings it keeps, at its own default
    feed.getConstructors.maxBy(_.getParameterCount).newInstance(kept).asInstanceOf[AnyRef]
  }

  /** The value of `record`'s case-class field `name`, where its class has one. */
  def field(record: Product, name: String): Option[Any] =
    record.productElementNames.zip(record.productIterator).collectFirst { case (`name`, value) => value }

  /** The text an optional (`Option[String]`) field holds: None where it holds none or the class has no such field. */
  def optionalText(record: Product, name: String): Option[String] = field(record, name).flatMap(_.asMatchable match { case some: Some[?] => some.value.asMatchable match { case text: String => Some(text); case _ => None }; case _ => None })

  /** `on.member(args…)` (or a val's getter, with no args), where its class has such a public member. */
  def call(on: AnyRef, member: String, args: AnyRef*): Option[AnyRef] =
    on.getClass.getMethods.find(m => m.getName == member && m.getParameterCount == args.size).map(_.invoke(on, args*))

  /** An agreement stage's open questions, as the families' (family, question) pairs, the posters to hash and the catalogue
   *  questions: off its one `wanted` set of `Question`s (2026-10-24), else the separate `wanted` (the pairs),
   *  `wantedPosters` and `wantedCatalogue` an older ref keeps. A `Question` is matched by its case's name, not its type. */
  def stageWanted(stage: AnyRef): (Set[(VoterFamily, String)], Set[agreement.AgreementStage.PosterQuestion], Set[CatalogueQuestion]) = {
    val wanted = call(stage, "wanted").get.asInstanceOf[Set[Any]]
    call(stage, "wantedPosters") match {
      case Some(posters) =>
        (wanted.asInstanceOf[Set[(VoterFamily, String)]], posters.asInstanceOf[Set[agreement.AgreementStage.PosterQuestion]],
          call(stage, "wantedCatalogue").get.asInstanceOf[Set[CatalogueQuestion]])
      case None =>
        def of(kind: String): Set[Product] = wanted.map(_.asMatchable).collect { case q: Product if q.productPrefix == kind => q }
        (of("Family").map(q => (q.productElement(0).asInstanceOf[VoterFamily], q.productElement(1).asInstanceOf[String])),
          of("Poster").map(_.productElement(0).asInstanceOf[agreement.AgreementStage.PosterQuestion]),
          of("Catalogue").map(_.productElement(0).asInstanceOf[CatalogueQuestion]))
    }
  }

  /** `own` as the interface `iface`, the `members` named passed to `inner` instead — where `iface` has them. A tool file's
   *  wrapper overrides only what the oldest ref has, so it cannot override a lookup a newer ref added
   *  (`IdentityLookups.overview`, 2026-10-18): named here, the wrapper passes it through to its source, and in a ref
   *  without it the name matches nothing. */
  def passing[T <: AnyRef](iface: Class[T], own: T, inner: T, members: Set[String]): T =
    java.lang.reflect.Proxy.newProxyInstance(iface.getClassLoader, Array[Class[?]](iface), (_, method, args) => {
      val target = if members(method.getName) then inner else own
      try method.invoke(target, Option(args).getOrElse(Array.empty[AnyRef])*)
      catch { case e: java.lang.reflect.InvocationTargetException => throw e.getCause }
    }).asInstanceOf[T]

  /** The worker wiring's agreement policy object (`identities`, `listedOn`), under the name the ref gives it:
   *  `AgreementWiring` (2026-11-20), `IdentityProjectionWiring` before, `IdentityCutoverWiring` before 2026-10-18. */
  lazy val projectionWiring: AnyRef =
    Seq("modules.wiring.AgreementWiring$", "modules.wiring.IdentityProjectionWiring$", "modules.wiring.IdentityCutoverWiring$").iterator
      .flatMap(name => scala.util.Try(Class.forName(name).getField("MODULE$").get(null)).toOption)
      .filter(_.getClass.getMethods.exists(_.getName == "listedOn")).nextOption()
      .getOrElse(throw new IllegalStateException("this ref has no AgreementWiring, IdentityProjectionWiring nor IdentityCutoverWiring"))

  /** The listing set the identity model resolves off `byCinema`: `ModelRead.corpus`, prod's lean read, where the ref has
   *  it; read whole (`Listing.corpus`) in a ref from before it (2026-10-21), as that ref's own replays read them. */
  def modelCorpus(byCinema: Iterable[(models.Cinema, Seq[models.CinemaMovie])], normalizer: services.titles.TitleNormalizer): Seq[Listing] =
    scala.util.Try(Class.forName("services.identity.ModelRead$").getField("MODULE$").get(null)).toOption
      .flatMap(read => call(read, "corpus", byCinema, normalizer)).map(_.asInstanceOf[Seq[Listing]])
      .getOrElse(Listing.corpus(byCinema, normalizer))

  /** Why each listing `wanted` selects resolved as it did -- each explanation's decision and its rendered lines --, unpinned
   *  under the resolver's calibration and decorations: `ListingExplanation.of` where the ref has it (2026-11-19), else
   *  `IdentityResolver.explain`, which it was before. */
  def explanations(listings: Iterable[Listing], lookups: IdentityLookups, normalizer: services.titles.TitleNormalizer)(
      wanted: Set[models.ListingKey]): Seq[(ResolverDecision, Seq[String])] = {
    val (owner, name) = scala.util.Try(Class.forName("services.identity.ListingExplanation$").getField("MODULE$").get(null)).toOption
      .fold[(AnyRef, String)](IdentityResolver -> "explain")(_ -> "of")
    call(owner, name, listings, lookups, normalizer, IdentityCalibration.resolver, PinConstraints(Nil), TitleDecorations.resolver, wanted)
      .getOrElse(throw new IllegalStateException(s"this ref has no $name of seven arguments")).asInstanceOf[Seq[Product & AnyRef]]
      .map(explanation => field(explanation, "decision").get.asInstanceOf[ResolverDecision] -> call(explanation, "render").get.asInstanceOf[Seq[String]])
  }

  /** The resolve's inputs over `pins` (its calibration, pins and title decorations) as production builds them:
   *  `ResolveInputs.of` where the ref has it (2026-10-25), the one builder the worker and the drift checks use, else as an
   *  older ref's resolve defaulted them. An input this tool does not pass on (a field of `ResolveInputs` beyond these
   *  three) is refused, never dropped: the slice would decide without it while the worker decides with it. */
  def resolveInputs(pins: Seq[Pin]): (IdentityCalibration, PinConstraints, TitleDecorations) =
    scala.util.Try(Class.forName("services.identity.ResolveInputs$").getField("MODULE$").get(null)).toOption
      .fold((IdentityCalibration.resolver, PinConstraints(pins), TitleDecorations.resolver)) { builder =>
        val inputs = call(builder, "of", pins).getOrElse(throw new IllegalStateException("ResolveInputs.of no longer takes the pins alone: " +
          "pass its new input in OlderRefs.resolveInputs")).asInstanceOf[Product]
        val unread = inputs.productElementNames.toSet -- ResolvedInputs
        require(unread.isEmpty, s"ResolveInputs holds ${unread.mkString(", ")}, which OlderRefs.resolveInputs does not pass on: pass it")
        (field(inputs, "calibration").get.asInstanceOf[IdentityCalibration], field(inputs, "pins").get.asInstanceOf[PinConstraints],
          field(inputs, "decorations").get.asInstanceOf[TitleDecorations])
      }

  /** The inputs [[resolveInputs]] passes on. */
  val ResolvedInputs: Set[String] = Set("calibration", "pins", "decorations")

  /** A TMDB client over `fetch` that never sleeps: an older ref's client retries a failure itself and takes the pause
   *  between tries as `retrySleep` (gone 2026-10-24, the wire's `RetryingHttpFetch` retries since), passed a no-op here;
   *  a newer one has no such parameter. Every other parameter at its default (a fresh `JsonBodies` where the ref has one).
   *  The class built is `clients.HttpTmdbClient` where the ref has it (TmdbClient its port since 2026-11-18), else the
   *  older ref's concrete `clients.TmdbClient`. */
  def tmdbClient(fetch: tools.HttpFetch, key: settings.TmdbApiKey, language: java.util.Locale): clients.TmdbClient = {
    val noSleep: Long => Unit = _ => ()
    val implementation = scala.util.Try(Class.forName("clients.HttpTmdbClient")).getOrElse(classOf[clients.TmdbClient])
    val constructor = implementation.getConstructors.maxBy(_.getParameterCount)
    val args = constructor.getParameterTypes.map {
      case t if t == classOf[tools.HttpFetch]        => fetch
      case t if t == classOf[Option[?]]              => Some(key)
      case t if t == classOf[java.util.Locale]       => language
      case t if t == classOf[Function1[?, ?]]        => noSleep
      case t                                         => t.getConstructor().newInstance()
    }
    constructor.newInstance(args.map(_.asInstanceOf[AnyRef])*).asInstanceOf[clients.TmdbClient]
  }

  /** An agreement stage over these sources, every other role at its default: through the specs' builder
   *  (`agreement.AgreementStageFixture`, testkit) where the ref has it (2026-11-20, when the stage came to take its
   *  pipeline whole), else the stage's own constructor, which took them itself. Both take them at the same positions (the
   *  builder keeps the constructor's order), so each is called by position, every argument not given its own default.
   *  `attempted`: has a question been asked (none, or a ref whose stage takes no such function: the ref's own default).
   *  Optional, so an older ref's caller that passes none compiles against this one (the what-if's and the old-ref test's
   *  layout of a ref beside the head's tools). */
  def agreementStage(families: AnyRef, venuePages: AnyRef, normalizer: AnyRef, calibration: AnyRef, tmdbOf: RefImdbId => Answer[Option[RefTmdbId]], stored: AnyRef,
                     clock: AnyRef, posters: AnyRef, tmdb: AnyRef, identities: AnyRef, catalogue: AnyRef, listedOn: AnyRef,
                     correctionPostersAtOnce: Int, correctionsPerApply: Int, attempted: Option[Any => Boolean] = None): agreement.AgreementStage = {
    val passed = Map(0 -> families, 1 -> venuePages, 2 -> normalizer, 3 -> calibration, 4 -> tmdbOf, 5 -> stored, 8 -> clock,
      10 -> posters, 11 -> tmdb, 12 -> identities, 14 -> catalogue, 15 -> listedOn,
      16 -> Int.box(correctionPostersAtOnce), 17 -> Int.box(correctionsPerApply))
    def module(name: String): Option[AnyRef] = scala.util.Try(Class.forName(name).getField("MODULE$").get(null)).toOption
    // `attempted` is the parameter right after `askNow` in every ref that takes it (since 2026-10-24: 19th, then 20th), so
    // it is placed by askNow's type, not by a number; a ref without askNow keeps its own default
    def arguments(types: Array[Class[?]], owner: AnyRef, defaultGetter: String): Array[AnyRef] = {
      val attemptedAt = types.indexWhere(_.getName.endsWith("AgreementStage$AskNow")) match { case -1 => -1; case askNow => askNow + 1 }
      Array.tabulate(types.length) { i =>
        (if i == attemptedAt then attempted else passed.get(i)).getOrElse(owner.getClass.getMethod(s"$defaultGetter${i + 1}").invoke(owner))
      }
    }
    module("services.identity.agreement.AgreementStageFixture$") match {
      case Some(builder) =>
        val build = builder.getClass.getMethods.filter(_.getName == "apply").maxBy(_.getParameterCount)
        build.invoke(builder, arguments(build.getParameterTypes, builder, "apply$default$")*).asInstanceOf[agreement.AgreementStage]
      case None =>
        val construct = classOf[agreement.AgreementStage].getConstructors.maxBy(_.getParameterCount)
        construct.newInstance(arguments(construct.getParameterTypes, module("services.identity.agreement.AgreementStage$").get,
          "$lessinit$greater$default$")*).asInstanceOf[agreement.AgreementStage]
    }
  }

  /** The lookups added after the oldest ref a tool runs under, which its wrappers pass to their source ([[passing]]). */
  val NewerLookups: Set[String] = Set("overview", "numbersFilmsByTmdbId")

  /** Stage A over `listings` (their order the walk's), its answers gathered from `lookups`: a ref from 2026-12-09 on
   *  through `CandidateGeneration.gathered` (its constructor asks nothing: CLAUDE.md, "No IO at construction"), one from
   *  2026-12-01 in rounds as its generation is built (no `lazyLookups`), an older one under its `lazyLookups = false`. */
  def generation(listings: Seq[Listing], lookups: IdentityLookups, normalizer: AnyRef, pins: AnyRef, decorations: AnyRef): CandidateGeneration =
    CandidateGeneration.getClass.getMethods.find(m => m.getName == "gathered" && m.getParameterCount == 6) match {
      case Some(gathered) => gathered.invoke(CandidateGeneration, listings, lookups, normalizer, pins, decorations, None).asInstanceOf[CandidateGeneration]
      case None           => constructed(listings, lookups, normalizer, pins, decorations)
    }

  private def constructed(listings: Seq[Listing], lookups: IdentityLookups, normalizer: AnyRef, pins: AnyRef, decorations: AnyRef): CandidateGeneration = {
    val built = classOf[CandidateGeneration].getConstructors.maxBy(_.getParameterCount)
    val args  = Seq[AnyRef](listings, lookups, normalizer, pins, decorations) ++
      Option.when(built.getParameterCount == 7)(java.lang.Boolean.FALSE) :+ None
    built.newInstance(args*).asInstanceOf[CandidateGeneration]
  }
}
