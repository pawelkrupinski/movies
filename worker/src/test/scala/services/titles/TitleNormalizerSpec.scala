package services.titles

import services.movies.*


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.titles.rules.{TitleRules, TitleRuleSet}
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.ThePoint.thePoint

class TitleNormalizerSpec extends AnyFlatSpec with Matchers {

  private val titles = SingleCountryNormalizer.titleNormalizer
  import titles.mergeKey

  // ── The Mandalorian merge — the headline scenario ─────────────────────────

  "mergeKey" should "collapse all three Mandalorian variants to one key" in {
    val titles = Seq(
      "Mandalorian & Grogu",
      "Gwiezdne Wojny: Mandalorian i Grogu",
      "Mandalorian i Grogu"
    )
    thePoint {
      titles.map(t => mergeKey(t, titles)).toSet should have size 1
    }
  }

  it should "collapse 'Mandalorian & Grogu' with 'Mandalorian i Grogu'" in {
    val titles = Seq("Mandalorian & Grogu", "Mandalorian i Grogu")
    thePoint {
      mergeKey("Mandalorian & Grogu", titles) shouldBe mergeKey("Mandalorian i Grogu", titles)
    }
  }

  it should "collapse 'Gwiezdne Wojny: Mandalorian i Grogu' with 'Mandalorian i Grogu'" in {
    val titles = Seq("Gwiezdne Wojny: Mandalorian i Grogu", "Mandalorian i Grogu")
    thePoint {
      mergeKey("Gwiezdne Wojny: Mandalorian i Grogu", titles) shouldBe
        mergeKey("Mandalorian i Grogu", titles)
    }
  }

  it should "collapse 'Gwiezdne Wojny: Mandalorian & Grogu' with 'Mandalorian i Grogu' (both rules)" in {
    val titles = Seq("Gwiezdne Wojny: Mandalorian & Grogu", "Mandalorian i Grogu")
    thePoint {
      mergeKey("Gwiezdne Wojny: Mandalorian & Grogu", titles) shouldBe
        mergeKey("Mandalorian i Grogu", titles)
    }
  }

  // ── Safety: only merge when there's actually a partner title ──────────────

  it should "keep 'Gwiezdne Wojny: A New Hope' intact when nothing else reduces to it" in {
    val titles = Seq("Gwiezdne Wojny: A New Hope")
    thePoint {
      mergeKey("Gwiezdne Wojny: A New Hope", titles) shouldBe "gwiezdne wojny: a new hope"
    }
  }

  it should "keep 'Pizza & Pasta' intact when nothing else reduces to 'Pizza i Pasta'" in {
    val titles = Seq("Pizza & Pasta", "Some Other Film")
    thePoint {
      mergeKey("Pizza & Pasta", titles) shouldBe "pizza & pasta"
    }
  }

  it should "not strip the prefix when only the prefixed variant exists" in {
    val titles = Seq("Gwiezdne Wojny: Solo", "Diabeł ubiera się u Prady 2")
    thePoint {
      mergeKey("Gwiezdne Wojny: Solo", titles) shouldBe "gwiezdne wojny: solo"
    }
  }

  // ── Decoration is NOT part of identity ────────────────────────────────────

  // The structural decoration strip ("- wersja X" / restored / Cykl / slash)
  // feeds the external-lookup tiers (searchTitle / apiQuery) but NOT `canonical`.
  // So a decoration edition keys by its OWN form and stays a SEPARATE row from
  // the base film — the same rule the cache enforces via keyOf → sanitize.
  // (`searchTitle` itself still strips these — see below.)
  //
  // The Polish "N. rocznica" anniversary suffix is the ONE decoration that has
  // since been promoted to `canonical` (`xtra-canonical-rocznica-suffix`): a
  // round-anniversary re-release is the same film, and keeping it apart gave
  // kinowo.net a second card and a second slug for it. Its English sibling
  // ("40th Anniversary") stays query-only — the rule is deliberately scoped to
  // the Polish nominative, so the UK corpus is untouched.

  it should "NOT merge 'Top Gun 40th Anniversary' with 'Top Gun' (decoration keys on its own)" in {
    val titles = Seq("Top Gun 40th Anniversary", "Top Gun")
    thePoint {
      mergeKey("Top Gun 40th Anniversary", titles) should not be mergeKey("Top Gun", titles)
    }
  }

  it should "merge a Polish 'N. rocznica' variant onto the base film" in {
    val titles = Seq("Top gun | 40 rocznica", "Top Gun")
    thePoint {
      mergeKey("Top gun | 40 rocznica", titles) shouldBe mergeKey("Top Gun", titles)
    }
  }

  it should "NOT merge 'Wersja zremasterowana' with the base film" in {
    val titles = Seq("Żywot Briana Grupy Monty Pythona. Wersja zremasterowana",
                     "Żywot Briana Grupy Monty Pythona")
    thePoint {
      mergeKey(titles.head, titles) should not be mergeKey(titles.last, titles)
    }
  }

  it should "leave the anniversary title untouched when no base film is in the corpus" in {
    val titles = Seq("Top Gun 40th Anniversary")
    thePoint {
      mergeKey("Top Gun 40th Anniversary", titles) shouldBe "top gun 40th anniversary"
    }
  }

  it should "still collapse 'Mortal Kombat 2' and 'Mortal Kombat II' via Roman normalisation" in {
    val titles = Seq("Mortal Kombat 2", "Mortal Kombat II")
    thePoint {
      mergeKey("Mortal Kombat 2", titles) shouldBe mergeKey("Mortal Kombat II", titles)
    }
  }

  // A bare trailing numeral already romanises, so "skarpetek 3" and Helios's
  // Roman "skarpetek III" share an identity key with no extra rule. (A numeral
  // that clings a trailing "." — "skarpetek 3. Ale kosmos!" — does NOT romanise;
  // that family is unified by the `xtra-canonical-skarpetek-3` rule instead, NOT
  // by `normalize`, because a global dotted-numeral romanisation would also fire
  // on festival-edition prefixes like "17. PRZEGLĄD NOWEGO KINA FRANCUSKIEGO".)
  it should "unify the bare 'skarpetek 3' / 'skarpetek III' spellings via Roman normalisation" in {
    thePoint {
      titleNormalizer.sanitize("Niesamowite przygody skarpetek 3") shouldBe
        titleNormalizer.sanitize("Niesamowite przygody skarpetek III")
    }
  }

  // ── Punctuation-only duplicates ───────────────────────────────────────────
  //
  // Different cinemas format the same title differently — same words and
  // word order, only punctuation/whitespace differs (one omits a colon,
  // another uses a dash, etc.). Merge them.

  it should "collapse 'Top Gun Maverick' and 'Top Gun: Maverick' (punctuation-only diff)" in {
    val titles = Seq("Top Gun Maverick", "Top Gun: Maverick")
    thePoint {
      mergeKey("Top Gun Maverick", titles) shouldBe mergeKey("Top Gun: Maverick", titles)
    }
  }

  it should "leave 'Top Gun: Maverick' intact when no punctuation-stripped sibling exists" in {
    val titles = Seq("Top Gun: Maverick", "Top Gun")
    // No sibling reduces to "topgunmaverick", so the key stays the romanized
    // lower-case form of the input (no spurious cross-film merge with Top Gun).
    thePoint {
      mergeKey("Top Gun: Maverick", titles) shouldBe "top gun: maverick"
    }
  }

  it should "not merge films that differ in actual words, only matching siblings" in {
    val titles = Seq("Mortal Kombat II", "Mortal Kombat 2", "Mortal Kombat")
    // II ≡ 2 still collapses (Roman normalisation already handled this).
    // "Mortal Kombat" stays separate — its punctuation-strip "mortalkombat"
    // has no sibling, only "mortalkombatii" does.
    thePoint {
      mergeKey("Mortal Kombat II", titles) shouldBe mergeKey("Mortal Kombat 2", titles)
      mergeKey("Mortal Kombat", titles)    should not be mergeKey("Mortal Kombat II", titles)
    }
  }

  // ── No interaction between unrelated films ───────────────────────────────

  it should "give different keys to unrelated films sharing the corpus" in {
    val titles = Seq(
      "Mandalorian & Grogu",
      "Gwiezdne Wojny: Mandalorian i Grogu",
      "Mandalorian i Grogu",
      "Drama",
      "Top Gun"
    )
    val mandalorianKey = mergeKey("Mandalorian i Grogu", titles)
    thePoint {
      mergeKey("Drama", titles)        should not be mandalorianKey
      mergeKey("Top Gun", titles)      should not be mandalorianKey
    }
  }

  it should "be case-insensitive in its output (so toLowerCase comparison still works)" in {
    val titles = Seq("Mandalorian & Grogu", "Mandalorian i Grogu")
    val keys   = titles.map(t => mergeKey(t, titles))
    thePoint {
      keys.foreach(k => k shouldBe k.toLowerCase(java.util.Locale.ROOT))
    }
  }

  // ── preferredDisplay ──────────────────────────────────────────────────────

  import titles.preferredDisplay

  "preferredDisplay" should "prefer 'i' over '&' when both spellings are present" in {
    thePoint {
      preferredDisplay(Seq("Mandalorian & Grogu", "Mandalorian i Grogu")) shouldBe Some("Mandalorian i Grogu")
    }
  }

  it should "still prefer 'i' regardless of input order" in {
    thePoint {
      preferredDisplay(Seq("Mandalorian i Grogu", "Mandalorian & Grogu")) shouldBe Some("Mandalorian i Grogu")
    }
  }

  // The ampersand unification applies to a group of ONE too. It used to be skipped there,
  // on the reasoning that a lone title had not triggered a merge — but the pool size is a
  // property of who is asking, not of the film: the settle offers one variant and the
  // hydrate offers two, so the two disagreed forever and the settle rewrote those rows
  // after every boot. ' & ' and ' i ' already share an identity (`sanitize` folds them),
  // so this only decides which of one film's spellings is shown.
  it should "unify ' & ' to ' i ' even when it is the only spelling" in {
    thePoint {
      preferredDisplay(Seq("Mandalorian & Grogu")) shouldBe Some("Mandalorian i Grogu")
    }
  }

  it should "return None for an empty group" in {
    thePoint {
      preferredDisplay(Nil) shouldBe None
    }
  }

  it should "prefer 'Mandalorian i Grogu' over 'Gwiezdne Wojny: Mandalorian i Grogu' when both exist" in {
    thePoint {
      preferredDisplay(Seq(
        "Gwiezdne Wojny: Mandalorian i Grogu",
        "Mandalorian i Grogu"
      )) shouldBe Some("Mandalorian i Grogu")
    }
  }

  it should "deterministically pick 'Mandalorian i Grogu' from all three Mandalorian variants" in {
    thePoint {
      preferredDisplay(Seq(
        "Mandalorian & Grogu",
        "Gwiezdne Wojny: Mandalorian i Grogu",
        "Mandalorian i Grogu"
      )) shouldBe Some("Mandalorian i Grogu")
    }
  }

  it should "be order-independent for the three-variant Mandalorian case" in {
    val variants = Seq(
      "Mandalorian & Grogu",
      "Gwiezdne Wojny: Mandalorian i Grogu",
      "Mandalorian i Grogu"
    )
    thePoint {
      variants.permutations.foreach { perm =>
        preferredDisplay(perm) shouldBe Some("Mandalorian i Grogu")
      }
    }
  }

  it should "synthesise 'Mandalorian i Grogu' when only '& ' and prefixed 'i' variants are present" in {
    // Neither "Mandalorian i Grogu" form is literally in the input — the
    // canonical form is constructed on the fly so the prefix never leaks
    // into a merged schedule's display title.
    thePoint {
      preferredDisplay(Seq(
        "Mandalorian & Grogu",
        "Gwiezdne Wojny: Mandalorian i Grogu"
      )) shouldBe Some("Mandalorian i Grogu")
    }
  }

  // A STRIP is different from a rewrite: it deletes information, and only a genuine merge
  // earns that. A lone "Gwiezdne Wojny: A New Hope" no other spelling joined must keep the
  // only name a cinema ever gave it.
  it should "leave a standalone 'Gwiezdne Wojny:' title untouched (no merge → no strip)" in {
    thePoint {
      preferredDisplay(Seq("Gwiezdne Wojny: A New Hope")) shouldBe Some("Gwiezdne Wojny: A New Hope")
    }
  }

  it should "unify a standalone '&' title, which shares an identity with its 'i' spelling anyway" in {
    thePoint {
      preferredDisplay(Seq("Pizza & Pasta")) shouldBe Some("Pizza i Pasta")
    }
  }

  // ── preferredDisplay for punctuation-only duplicates ──────────────────────

  it should "prefer the colon variant when both 'Top Gun Maverick' and 'Top Gun: Maverick' are present" in {
    thePoint {
      preferredDisplay(Seq("Top Gun Maverick", "Top Gun: Maverick")) shouldBe Some("Top Gun: Maverick")
    }
  }

  it should "preserve the full accessibility tag on a Kino bez barier screening" in {
    // Simulates `MovieRecord.displayTitle`, which feeds the union of the
    // cinema's raw reported title and the row's cleanTitle (= recase of the
    // same raw title) into preferredDisplay. Both must end up as the full
    // "(AD + CC + PJM)" form so the user-visible title isn't truncated.
    val raw        = "Kino bez barier: Arco (AD + CC + PJM)"
    val cleanTitle = titleNormalizer.recase(raw)
    thePoint {
      preferredDisplay(Seq(raw, cleanTitle)) shouldBe Some(raw)
    }
  }

  it should "prefer 'Top Gun: Maverick' regardless of input order" in {
    thePoint {
      preferredDisplay(Seq("Top Gun: Maverick", "Top Gun Maverick")) shouldBe Some("Top Gun: Maverick")
    }
  }

  it should "prefer the diacritic spelling over a scraper-flattened ASCII one" in {
    // The old lexicographic tiebreak picked "Diabel" ('l' < 'ł'); the diacritic
    // axis must keep the proper Polish letter.
    thePoint {
      preferredDisplay(Seq("Diabel", "Diabeł")) shouldBe Some("Diabeł")
      preferredDisplay(Seq("Diabeł", "Diabel")) shouldBe Some("Diabeł")
    }
  }

  it should "treat trailing junk as junk, not as richer punctuation" in {
    // A stray trailing "." must not outrank the clean form via the punctuation
    // axis — interior punctuation is what that axis rewards.
    thePoint {
      preferredDisplay(Seq("Werdykt.", "Werdykt")) shouldBe Some("Werdykt")
    }
  }

  "wellFormedTitle" should "reject ALL-CAPS, double-space, and edge-junk titles" in {
    import TitleText.wellFormedTitle
    thePoint {
      wellFormedTitle("Drzewo magii")             shouldBe true
      wellFormedTitle("Diabeł ubiera się u Prady 2") shouldBe true
      wellFormedTitle("ALL YOU NEED IS KILL")     shouldBe false  // all-caps
      wellFormedTitle("Super Mario  Galaxy Film") shouldBe false  // double space
      wellFormedTitle("Zaproszenie.")             shouldBe false  // trailing junk
      wellFormedTitle("„Arco”")                   shouldBe false  // wrapping quotes
    }
  }

  // ── apiQuery (merged GlobalStructural tier) ────────────────────────────────
  //
  // apiQuery is the aggressive strip every external-API resolver (TMDB, Filmweb,
  // MC, RT, IMDb) uses: decoration PLUS programme prefix / accessibility tag /
  // "+ <event>" suffix, so "Kino bez barier: Freak Show (AD + CC + PJM)" queries
  // upstream as just "Freak Show". It does NOT feed the merge key — `sanitize`
  // keeps the banner — so the DKF / accessibility / event row stays its own
  // cache card while resolving off the bare film. The display title likewise
  // keeps the banner; only its CASING is normalised (see `recase` below).

  import titles.{apiQuery, programmePrefix, recase}

  "apiQuery" should "leave 'Orwell: 2 + 2 = 5' alone (the '+ <event>' suffix must start with a letter)" in {
    thePoint {
      apiQuery("Orwell: 2 + 2 = 5") shouldBe "Orwell: 2 + 2 = 5"
    }
  }

  it should "strip the 'Kino bez barier:' programme prefix" in {
    thePoint {
      apiQuery("Kino bez barier: Freak Show") shouldBe "Freak Show"
    }
  }

  it should "leave a Cyrillic title in its original script (TMDB resolves Cyrillic; the merge fold romanizes elsewhere)" in {
    // apiQuery IS the literal TMDB query, which stays Cyrillic — TMDB matches its
    // Ukrainian alt-title index. Cross-script folding lives on the canonicalizer
    // union key, not here (see FilmCanonicalizerSpec's romanized-search-title case).
    thePoint {
      apiQuery("Ваяна") shouldBe "Ваяна"
    }
  }

  it should "strip the trailing accessibility tag '(AD + CC + PJM)'" in {
    thePoint {
      apiQuery("Freak Show (AD + CC + PJM)") shouldBe "Freak Show"
    }
  }

  it should "strip a truncated accessibility tag '(AD' (display-clipping artefact)" in {
    thePoint {
      apiQuery("Freak Show (AD") shouldBe "Freak Show"
    }
  }

  it should "strip both prefix and suffix in one pass" in {
    thePoint {
      apiQuery("Kino bez barier: Freak Show (AD + CC + PJM)") shouldBe "Freak Show"
    }
  }

  it should "strip the 'Pokaz sensorycznie przyjazny:' prefix for sensory-friendly screenings" in {
    thePoint {
      apiQuery("Pokaz sensorycznie przyjazny: Delfinek i ja 2") shouldBe "Delfinek i ja 2"
    }
  }

  it should "strip the 'Filmowe Poranki:' prefix (Helios morning-screening programme)" in {
    thePoint {
      apiQuery("Filmowe Poranki: Świnka Peppa, cz. 2") shouldBe "Świnka Peppa, cz. 2"
    }
  }

  it should "strip the kids-morning programme in its other spellings (singular, seasonal, subtitled)" in {
    // Same programme, different banners cinemas actually ship. All strip down
    // to the film for upstream lookups; the display row keeps the banner.
    thePoint {
      apiQuery("Filmowe Poranki - Miraculous: Biedronka i Czarny Kot") shouldBe "Biedronka i Czarny Kot"
      apiQuery("Filmowy Poranek: Tomek i Przyjaciele")                 shouldBe "Tomek i Przyjaciele"
      apiQuery("Filmowy Poranek - Tomek i Przyjaciele: Wielki wyścig") shouldBe "Wielki wyścig"
      apiQuery("Poranek dla dzieci: Pszczółka Maja")                   shouldBe "Pszczółka Maja"
      apiQuery("Zimowe Poranki z Bobem Budowniczym: Śnieżna przygoda") shouldBe "Śnieżna przygoda"
      // A real film whose own title carries a colon must NOT be eaten by the banner.
      apiQuery("Top Gun: Maverick") shouldBe "Top Gun: Maverick"
    }
  }

  it should "strip the 'Filmowe spotkania z psychoanalizą:' prefix (Rialto themed screening)" in {
    thePoint {
      apiQuery("Filmowe spotkania z psychoanalizą: dobry chłopiec") shouldBe "dobry chłopiec"
    }
  }

  it should "strip the 'Filmowy Klub Seniora:' prefix (Rialto senior-club screening)" in {
    // Kept its own cache row (a senior-club showing is listed separately) but
    // enriched off the clean base title upstream.
    thePoint {
      apiQuery("Filmowy Klub Seniora: Ojczyzna") shouldBe "Ojczyzna"
    }
  }

  it should "strip the 'Dyskusyjny Klub Filmowy:' prefix for ratings/enrichment but keep it on the row" in {
    // Film-club screenings are their own row but rate/enrich off the clean title.
    // Case-insensitive: cinemas report it upper-cased ("DYSKUSYJNY KLUB FILMOWY: ").
    thePoint {
      apiQuery("Dyskusyjny Klub Filmowy: Vertigo") shouldBe "Vertigo"
      apiQuery("DYSKUSYJNY KLUB FILMOWY: Vertigo") shouldBe "Vertigo"
      programmePrefix("DYSKUSYJNY KLUB FILMOWY: Vertigo") shouldBe Some("DYSKUSYJNY KLUB FILMOWY: ")
    }
  }

  // ── programmePrefix — split point for prefix-vs-film-title casing ──────────

  "programmePrefix" should "return the matched prefix including the ': ' delimiter" in {
    thePoint {
      programmePrefix("Filmowy Klub Seniora: OJCZYZNA")              shouldBe Some("Filmowy Klub Seniora: ")
      programmePrefix("Filmowe spotkania z psychoanalizą: DOBRY CHŁOPIEC") shouldBe Some("Filmowe spotkania z psychoanalizą: ")
    }
  }

  it should "return None for a title without a recognised programme prefix" in {
    thePoint {
      programmePrefix("Mavka. Prawdziwy mit") shouldBe None
      programmePrefix("Top Gun: Maverick")    shouldBe None // a real colon title, not a programme
    }
  }

  it should "strip the 'Plenerowe Pałacowe:' prefix (Kino Pałacowe outdoor screenings)" in {
    thePoint {
      apiQuery("Plenerowe Pałacowe: La Grazia") shouldBe "La Grazia"
    }
  }

  it should "strip the 'Cinema Italia Oggi:' prefix (Italian-film festival banner)" in {
    thePoint {
      apiQuery("Cinema Italia Oggi: La Grande Bellezza") shouldBe "La Grande Bellezza"
    }
  }

  it should "leave a title with a colon that isn't a programme prefix alone" in {
    thePoint {
      apiQuery("Top Gun: Maverick") shouldBe "Top Gun: Maverick"
    }
  }

  it should "leave a title with parens that aren't an accessibility tag alone" in {
    thePoint {
      apiQuery("Annie (2014)") shouldBe "Annie (2014)"
    }
  }

  it should "still apply the decoration strippers (anniversary etc.)" in {
    thePoint {
      apiQuery("Top Gun 40th Anniversary") shouldBe "Top Gun"
    }
  }

  it should "strip the ' + <event>' screening suffix so the event screening enriches off the base film" in {
    // The display row keeps "Ojczyzna + spotkanie…" as its own card (sanitize
    // keeps the suffix); the external resolvers must still query the bare
    // "Ojczyzna" so the event screening shares the plain film's tmdbId / URLs.
    thePoint {
      apiQuery("Ojczyzna + spotkanie z producentką Ewą Puszczyńską") shouldBe "Ojczyzna"
    }
  }

  it should "strip a '<sep> … spotkanie <…>' meeting suffix introduced by any separator" in {
    // One generalised rule for the 'spotkanie' (meeting) annotation cinemas append
    // after a separator — pipe, plus, or dash — generalised over the spotkani- stem
    // (spotkanie / spotkania / spotkaniem), an arbitrary leading annotation, and an
    // arbitrary trailing phrase. The screening keeps its own display card; only the
    // external resolvers query the bare film.
    thePoint {
      apiQuery("Takie jest życie | spotkanie Beaty Kwiatkowskiej")              shouldBe "Takie jest życie"
      apiQuery("Ojczyzna | spotkanie z reżyserem")                             shouldBe "Ojczyzna"
      apiQuery("Ujście | SPOTKANIE z twórcami")                                shouldBe "Ujście"
      apiQuery("OJCZYZNA + spotkanie")                                         shouldBe "OJCZYZNA"
      apiQuery("Znaki Pana Śliwki + spotkanie z reżyserami")                   shouldBe "Znaki Pana Śliwki"
      // Dash-introduced, with annotation words between the separator and 'spotkanie'.
      apiQuery("Carmilla – pokaz z muzyką na żywo + spotkanie z Izabelą Trojanowską | Kino (nie)jawne: queerowe kody PRL-u") shouldBe "Carmilla"
      apiQuery("Wędrówka na północ – pokaz specjalny ze spotkaniem | gościni: podróżniczka Zuzanna Puchalska") shouldBe "Wędrówka na północ"
    }
  }

  it should "not amputate a film whose own title contains 'i' or 'spotkania'" in {
    // 'Piłat i inni' (Pilatus und andere): the conjunction 'i' must NOT be read as a
    // separator — only punctuation introduces the meeting annotation, so the bare
    // film survives.
    thePoint {
      apiQuery("Piłat i inni + spotkanie z prof. Anną Nacher") shouldBe "Piłat i inni"
      // 'Bliskie spotkania trzeciego stopnia' (Close Encounters) is a film: 'spotkania'
      // is followed by a lowercase ordinal, not a meeting tail (z / Capital / end), so
      // the lookahead leaves it intact even when a cycle banner precedes it (which the billing parse reads off: a
      // strand's piece, `BillingParse.work`).
      apiQuery("Kino cyrkularne | Bliskie spotkania trzeciego stopnia") shouldBe "Bliskie spotkania trzeciego stopnia"
    }
  }

  it should "strip a 'Spotkanie/Spotkania …:' meeting-cycle banner prefix" in {
    // The mirror of the suffix rule for the colon-introduced banner form, where the
    // film sits AFTER the colon. Anchored at start so a film carrying its own colon
    // is safe (see the SMOK / 'Trzy kolory: Czerwony' guard below).
    thePoint {
      apiQuery("SPOTKANIA FILOZOFICZNE: Wędrówka na północ")       shouldBe "Wędrówka na północ"
      apiQuery("Spotkanie filozoficzne: Wędrówka na północ")       shouldBe "Wędrówka na północ"
      apiQuery("FILMOWE SPOTKANIA Z PSYCHOLOGIĄ: Ojczyzna")        shouldBe "Ojczyzna"
      apiQuery("Spotkania Filmowe: Werdykt")                       shouldBe "Werdykt"
    }
  }

  it should "leave a film whose own title carries a colon alone (no leading spotkani- banner)" in {
    // 'SMOK (Spotkania Młodych Odkrywców Kina). Trzy kolory: Czerwony' — the banner
    // does not START with a spotkani- word, so the colon prefix rule never fires and
    // 'Trzy kolory: Czerwony' (Three Colours: Red) keeps its own colon.
    thePoint {
      apiQuery("Trzy kolory: Czerwony") shouldBe "Trzy kolory: Czerwony"
    }
  }

  // ── recase — shared banner-aware display casing applied to every scraper ────

  "recase" should "sentence-case an all-UPPERCASE title" in {
    thePoint {
      recase("OJCZYZNA")            shouldBe "Ojczyzna"
      recase("MAVKA. PRAWDZIWY MIT") shouldBe "Mavka. Prawdziwy mit" // caps after a 5-letter word + '. '
    }
  }

  it should "sentence-case an all-lowercase title" in {
    thePoint {
      recase("drzewo magii") shouldBe "Drzewo magii"
    }
  }

  it should "leave an already-mixed-case title byte-identical (guardrail)" in {
    thePoint {
      recase("Paris Saint-Germain") shouldBe "Paris Saint-Germain"
      recase("Moulin Rouge!")       shouldBe "Moulin Rouge!"
      // A LONE all-caps word inside an otherwise-cased title is almost always a
      // real acronym ("UEFA"), so it stays — only a run of 2+ shouted words is
      // re-cased (see below).
      recase("Liga Mistrzów UEFA - Finał 2026: Paris Saint-Germain") shouldBe
        "Liga Mistrzów UEFA - Finał 2026: Paris Saint-Germain"
    }
  }

  it should "down-case a run of 2+ shouted words inside an otherwise-cased title" in {
    thePoint {
      recase("FEDERICO FELLINI: Ciao a tutti! - Osiem i pół") shouldBe
        "Federico Fellini: Ciao a tutti! - Osiem i pół"
      // Two adjacent shouted words elsewhere in the title, too.
      recase("Rocky BALBOA RETURNS dzisiaj") shouldBe "Rocky Balboa Returns dzisiaj"
      // A pure roman numeral inside a shouted run keeps its caps.
      recase("Rocky BALBOA II powraca") shouldBe "Rocky Balboa II powraca"
      // A word merely MADE of numeral letters is a word: it is down-cased with the rest.
      recase("Captain America: CIVIL WAR") shouldBe "Captain America: Civil War"
      recase("Rocky BALBOA XIV powraca") shouldBe "Rocky Balboa XIV powraca"
      // ...and so do the few names of things a shout carries: Cinema City's XD screen, closed captions.
      recase("Rocky BALBOA RETURNS (CC)") shouldBe "Rocky Balboa Returns (CC)"
      recase("FESTIWAL KORELACJE: „Zaklęte Rewiry” z narracją Malcolma XD") shouldBe
        "Festiwal Korelacje: „Zaklęte Rewiry” z narracją Malcolma XD"
    }
  }

  it should "down-case a word a lowercase connective stranded out of the shout run" in {
    // "RYBKA ZWANA" is the run that flags the shout; "WANDA" is pulled in too
    // rather than left half-shouted, even though a lowercase "i" strands it out of
    // the run. (No identity-changing canonical strip here, so the guard adopts it.)
    thePoint {
      recase("RYBKA ZWANA i WANDA dzisiaj") shouldBe "Rybka Zwana i Wanda dzisiaj"
    }
  }

  it should "keep the original casing when re-casing would re-key the row's identity" in {
    // Down-casing "GWIEZDNE WOJNY:" → "Gwiezdne Wojny:" makes the case-sensitive
    // "Gwiezdne Wojny: " canonical strip fire (it doesn't match the all-caps form),
    // so the row would sanitize to a DIFFERENT key — scattering its merge and
    // spinning the staging fold. recase must leave such a title as scraped.
    //
    // Pinned to the DEFAULTS-only rule set so the case-sensitive `canonical-gwiezdne-wojny`
    // strip is the one in play: the full prod set ALSO carries the case-INSENSITIVE
    // `xtra-canonical-gwiezdne-wojny-ci`, which collapses BOTH spellings to the same
    // key — so recasing this exact title is then safe and recase rightly down-cases it.
    // The invariant under test is the guard MECHANISM (refuse a recase that re-keys),
    // so we exercise it with a rule set where the drift still exists.
    val seedRules = new TitleNormalizer(TitleRuleSet(TitleRules.all))
    val shout     = "GWIEZDNE WOJNY: MANDALORIAN i GROGU"
    thePoint {
      seedRules.recase(shout) shouldBe shout
      seedRules.sanitize(seedRules.recase(shout)) shouldBe seedRules.sanitize(shout)
    }
  }

  it should "split a programme banner and case the banner and film independently" in {
    // The banner and the film each get the guardrail applied on their own, so an
    // all-caps film after an all-caps banner keeps its own leading capital.
    thePoint {
      recase("FILMOWY KLUB SENIORA: OJCZYZNA") shouldBe "Filmowy klub seniora: Ojczyzna"
      recase("DYSKUSYJNY KLUB FILMOWY: VERTIGO") shouldBe "Dyskusyjny klub filmowy: Vertigo"
    }
  }

  it should "keep a mixed-case banner as reported while casing only the all-caps film half" in {
    thePoint {
      recase("Filmowy Klub Seniora: OJCZYZNA") shouldBe "Filmowy Klub Seniora: Ojczyzna"
    }
  }

  it should "leave a digit-only title alone (no letters to case)" in {
    thePoint {
      recase("2 + 2 = 5") shouldBe "2 + 2 = 5"
    }
  }

  // ── what a listing's title search sends (found by SearchQueryMarkersSpec over the recorded corpora) ──

  "searchQuery" should "peel a format tag a search strip leaves at the end" in {
    val listing = (cinema: models.Cinema, raw: String) => titles.searchQuery(titles.listingTitle(cinema, raw)._1)
    thePoint {
      listing(models.KinoApollo, "Diuna: Część trzecia 2D dubbing - pokaz specjalny") shouldBe "Diuna: Część trzecia"
      listing(models.KinoApollo, "STRASZNY FILM napisy - Młodzieżowy Klub Filmowy LEŻAK") shouldBe "Straszny Film"
      listing(models.KinoApollo, "LUNA I ROZGADANA ŚWINKA | 2D | DUB | BO |") shouldBe "Luna i rozgadana świnka"
      listing(models.KinoApollo, "ANDRE RIEU: NIECH ŻYJE MAASTRICHT! - 2D - Koncert") shouldBe "Andre Rieu: Niech Żyje Maastricht!"
      listing(models.KinoApollo, "Chłopiec i czapla (napisy PL) | Poniedziałki ze Studiem Ghibli") shouldBe "Chłopiec i czapla"
      listing(models.KinoApollo, "KINO PLENEROWE: Wartość sentymentalna - LEKTOR - WSTĘP WOLNY") shouldBe "Wartość sentymentalna"
      listing(models.KinoApollo, "Spider-Man. Całkiem nowy dzień (2D dubbing) - PRZEDPREMIERA!") shouldBe "Spider-Man. Całkiem nowy dzień"
    }
  }

  "listingTitle" should "peel Kino Cinema N's '2d pol' and keep a bracket the format strip cannot take whole" in {
    thePoint {
      titles.listingTitle(models.KinoApollo, "Lalka 2d pol")._1 shouldBe "Lalka"
      titles.listingTitle(models.KinoApollo, "REQUIEM DLA SNU w 4K")._1 shouldBe "REQUIEM DLA SNU"
      titles.listingTitle(models.KinoApollo, "Lalka (+ ENG SUBS)")._1 shouldBe "Lalka (+ ENG SUBS)"
      titles.listingTitle(models.KinoApollo, "Lalka (napisy)")._1 shouldBe "Lalka"
    }
  }

  it should "drop MOK Międzyrzecz's shouted 'PREMIERA' ahead of the format tag, at that venue only" in {
    thePoint {
      titles.listingTitle(models.KinoMOKMiedzyrzecz, "Witajcie w Hope PREMIERA 2D napisy")._1 shouldBe "Witajcie w Hope"
      titles.listingTitle(models.KinoMOKMiedzyrzecz, "Lalka PREMIERA")._1 shouldBe "Lalka"
      titles.listingTitle(models.KinoApollo, "Lalka PREMIERA")._1 shouldBe "Lalka PREMIERA"
      titles.listingTitle(models.KinoMOKMiedzyrzecz, "Witajcie w Hope premiera")._1 shouldBe "Witajcie w Hope"
    }
  }
}
