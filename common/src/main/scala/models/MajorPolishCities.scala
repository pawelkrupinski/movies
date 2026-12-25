package models

/* The 41 major Polish cities ([[MajorPolishCity]]): each one's slug, hand-declined labels and centre.
 * `data/pl/scripts/build_pages.py` and `build_venue_towns.py` read these declarations. */

case object Poznan extends MajorPolishCity(
  citySlug   = CitySlug("poznan"),
  cityLabels = CityLabels(nominative = "Poznań", genitivePlural = "poznańskich", locative = "Poznaniu"),
  centreLat  = 52.4064,
  centreLon  = 16.9252,
)

case object Wroclaw extends MajorPolishCity(
  citySlug   = CitySlug("wroclaw"),
  cityLabels = CityLabels(nominative = "Wrocław", genitivePlural = "wrocławskich", locative = "Wrocławiu"),
  centreLat  = 51.1079,
  centreLon  = 17.0385,
)

case object Warszawa extends MajorPolishCity(
  citySlug   = CitySlug("warszawa"),
  cityLabels = CityLabels(nominative = "Warszawa", genitivePlural = "warszawskich", locative = "Warszawie"),
  centreLat  = 52.2297,
  centreLon  = 21.0122,
)

case object Krakow extends MajorPolishCity(
  citySlug   = CitySlug("krakow"),
  cityLabels = CityLabels(nominative = "Kraków", genitivePlural = "krakowskich", locative = "Krakowie"),
  centreLat  = 50.0647,
  centreLon  = 19.9450,
)

case object Lodz extends MajorPolishCity(
  citySlug   = CitySlug("lodz"),
  cityLabels = CityLabels(nominative = "Łódź", genitivePlural = "łódzkich", locative = "Łodzi"),
  centreLat  = 51.7592,
  centreLon  = 19.4560,
)

case object Katowice extends MajorPolishCity(
  citySlug   = CitySlug("katowice"),
  cityLabels = CityLabels(nominative = "Katowice", genitivePlural = "katowickich", locative = "Katowicach"),
  centreLat  = 50.2649,
  centreLon  = 19.0238,
)

case object Szczecin extends MajorPolishCity(
  citySlug   = CitySlug("szczecin"),
  cityLabels = CityLabels(nominative = "Szczecin", genitivePlural = "szczecińskich", locative = "Szczecinie"),
  centreLat  = 53.4285,
  centreLon  = 14.5528,
)

case object Bialystok extends MajorPolishCity(
  citySlug   = CitySlug("bialystok"),
  cityLabels = CityLabels(nominative = "Białystok", genitivePlural = "białostockich", locative = "Białymstoku"),
  centreLat  = 53.1325,
  centreLon  = 23.1688,
)

/** The Tri-City (Gdańsk · Gdynia · Sopot) as one repertoire scope. Centred on
 *  Sopot, the geographic middle of the three towns, so the nearest-city pick
 *  resolves anywhere in the conurbation. */
case object Trojmiasto extends MajorPolishCity(
  citySlug   = CitySlug("trojmiasto"),
  cityLabels = CityLabels(nominative = "Trójmiasto", genitivePlural = "trójmiejskich", locative = "Trójmieście"),
  centreLat  = 54.4416,
  centreLon  = 18.5601,
) {
  /** The three towns the conurbation is, biggest first, then any other town the
   *  venue table files one of its venues under. Its satellite towns (Rumia,
   *  Wejherowo, Pruszcz Gdański) are pages of their own now. Needed at all
   *  because "Trójmiasto" is a name nobody searches a cinema by: only "Gdańsk"
   *  appeared on the page, inside `Multikino Gdańsk`. */
  override protected val extraPlaces: Seq[String] = (homeTowns ++ TownRanking.ofVenues(cinemas)).distinct
  /** No venue sits in "Trójmiasto": the unannotated ones are in its three towns. */
  override def homeTowns: Seq[String] = Seq("Gdańsk", "Gdynia", "Sopot")
}

case object Bydgoszcz extends MajorPolishCity(
  citySlug   = CitySlug("bydgoszcz"),
  cityLabels = CityLabels(nominative = "Bydgoszcz", genitivePlural = "bydgoskich", locative = "Bydgoszczy"),
  centreLat  = 53.1235,
  centreLon  = 18.0084,
)

case object Lublin extends MajorPolishCity(
  citySlug   = CitySlug("lublin"),
  cityLabels = CityLabels(nominative = "Lublin", genitivePlural = "lubelskich", locative = "Lublinie"),
  centreLat  = 51.2465,
  centreLon  = 22.5684,
)

case object Czestochowa extends MajorPolishCity(
  citySlug   = CitySlug("czestochowa"),
  cityLabels = CityLabels(nominative = "Częstochowa", genitivePlural = "częstochowskich", locative = "Częstochowie"),
  centreLat  = 50.8118,
  centreLon  = 19.1203,
)

case object Radom extends MajorPolishCity(
  citySlug   = CitySlug("radom"),
  cityLabels = CityLabels(nominative = "Radom", genitivePlural = "radomskich", locative = "Radomiu"),
  centreLat  = 51.4027,
  centreLon  = 21.1471,
)

case object Sosnowiec extends MajorPolishCity(
  citySlug   = CitySlug("sosnowiec"),
  cityLabels = CityLabels(nominative = "Sosnowiec", genitivePlural = "sosnowieckich", locative = "Sosnowcu"),
  centreLat  = 50.2863,
  centreLon  = 19.1041,
)

case object Torun extends MajorPolishCity(
  citySlug   = CitySlug("torun"),
  cityLabels = CityLabels(nominative = "Toruń", genitivePlural = "toruńskich", locative = "Toruniu"),
  centreLat  = 53.0138,
  centreLon  = 18.5984,
)

case object Kielce extends MajorPolishCity(
  citySlug   = CitySlug("kielce"),
  cityLabels = CityLabels(nominative = "Kielce", genitivePlural = "kieleckich", locative = "Kielcach"),
  centreLat  = 50.8661,
  centreLon  = 20.6286,
)

case object Rzeszow extends MajorPolishCity(
  citySlug   = CitySlug("rzeszow"),
  cityLabels = CityLabels(nominative = "Rzeszów", genitivePlural = "rzeszowskich", locative = "Rzeszowie"),
  centreLat  = 50.0413,
  centreLon  = 21.9990,
)

case object Gliwice extends MajorPolishCity(
  citySlug   = CitySlug("gliwice"),
  cityLabels = CityLabels(nominative = "Gliwice", genitivePlural = "gliwickich", locative = "Gliwicach"),
  centreLat  = 50.2945,
  centreLon  = 18.6714,
)

case object Zabrze extends MajorPolishCity(
  citySlug   = CitySlug("zabrze"),
  cityLabels = CityLabels(nominative = "Zabrze", genitivePlural = "zabrzańskich", locative = "Zabrzu"),
  centreLat  = 50.3249,
  centreLon  = 18.7857,
)

// ── New mid-size cities (national-chain coverage) ─────────────────────────────

case object Olsztyn extends MajorPolishCity(
  citySlug   = CitySlug("olsztyn"),
  cityLabels = CityLabels(nominative = "Olsztyn", genitivePlural = "olsztyńskich", locative = "Olsztynie"),
  centreLat  = 53.7784,
  centreLon  = 20.4801,
)

case object BielskoBiala extends MajorPolishCity(
  citySlug   = CitySlug("bielsko-biala"),
  cityLabels = CityLabels(nominative = "Bielsko-Biała", genitivePlural = "bielskich", locative = "Bielsku-Białej"),
  centreLat  = 49.8224,
  centreLon  = 19.0584,
)

case object Opole extends MajorPolishCity(
  citySlug   = CitySlug("opole"),
  cityLabels = CityLabels(nominative = "Opole", genitivePlural = "opolskich", locative = "Opolu"),
  centreLat  = 50.6751,
  centreLon  = 17.9213,
)

case object Rybnik extends MajorPolishCity(
  citySlug   = CitySlug("rybnik"),
  cityLabels = CityLabels(nominative = "Rybnik", genitivePlural = "rybnickich", locative = "Rybniku"),
  centreLat  = 50.0971,
  centreLon  = 18.5416,
)

case object GorzowWielkopolski extends MajorPolishCity(
  citySlug   = CitySlug("gorzow-wielkopolski"),
  cityLabels = CityLabels(nominative = "Gorzów Wielkopolski", genitivePlural = "gorzowskich", locative = "Gorzowie Wielkopolskim"),
  centreLat  = 52.7368,
  centreLon  = 15.2288,
)

case object Elblag extends MajorPolishCity(
  citySlug   = CitySlug("elblag"),
  cityLabels = CityLabels(nominative = "Elbląg", genitivePlural = "elbląskich", locative = "Elblągu"),
  centreLat  = 54.1522,
  centreLon  = 19.4088,
)

case object Koszalin extends MajorPolishCity(
  citySlug   = CitySlug("koszalin"),
  cityLabels = CityLabels(nominative = "Koszalin", genitivePlural = "koszalińskich", locative = "Koszalinie"),
  centreLat  = 54.1943,
  centreLon  = 16.1722,
)

case object Kalisz extends MajorPolishCity(
  citySlug   = CitySlug("kalisz"),
  cityLabels = CityLabels(nominative = "Kalisz", genitivePlural = "kaliskich", locative = "Kaliszu"),
  centreLat  = 51.7611,
  centreLon  = 18.0911,
)

case object ZielonaGora extends MajorPolishCity(
  citySlug   = CitySlug("zielona-gora"),
  cityLabels = CityLabels(nominative = "Zielona Góra", genitivePlural = "zielonogórskich", locative = "Zielonej Górze"),
  centreLat  = 51.9356,
  centreLon  = 15.5062,
)

case object Tychy extends MajorPolishCity(
  citySlug   = CitySlug("tychy"),
  cityLabels = CityLabels(nominative = "Tychy", genitivePlural = "tyskich", locative = "Tychach"),
  centreLat  = 50.1357,
  centreLon  = 18.9985,
)

case object Walbrzych extends MajorPolishCity(
  citySlug   = CitySlug("walbrzych"),
  cityLabels = CityLabels(nominative = "Wałbrzych", genitivePlural = "wałbrzyskich", locative = "Wałbrzychu"),
  centreLat  = 50.7714,
  centreLon  = 16.2845,
)

case object Tarnow extends MajorPolishCity(
  citySlug   = CitySlug("tarnow"),
  cityLabels = CityLabels(nominative = "Tarnów", genitivePlural = "tarnowskich", locative = "Tarnowie"),
  centreLat  = 50.0121,
  centreLon  = 20.9858,
)

case object Wloclawek extends MajorPolishCity(
  citySlug   = CitySlug("wloclawek"),
  cityLabels = CityLabels(nominative = "Włocławek", genitivePlural = "włocławskich", locative = "Włocławku"),
  centreLat  = 52.6483,
  centreLon  = 19.0677,
)

case object Legnica extends MajorPolishCity(
  citySlug   = CitySlug("legnica"),
  cityLabels = CityLabels(nominative = "Legnica", genitivePlural = "legnickich", locative = "Legnicy"),
  centreLat  = 51.2070,
  centreLon  = 16.1619,
)

case object Plock extends MajorPolishCity(
  citySlug   = CitySlug("plock"),
  cityLabels = CityLabels(nominative = "Płock", genitivePlural = "płockich", locative = "Płocku"),
  centreLat  = 52.5468,
  centreLon  = 19.7064,
)

case object Bytom extends MajorPolishCity(
  citySlug   = CitySlug("bytom"),
  cityLabels = CityLabels(nominative = "Bytom", genitivePlural = "bytomskich", locative = "Bytomiu"),
  centreLat  = 50.3483,
  centreLon  = 18.9157,
)

case object DabrowaGornicza extends MajorPolishCity(
  citySlug   = CitySlug("dabrowa-gornicza"),
  cityLabels = CityLabels(nominative = "Dąbrowa Górnicza", genitivePlural = "dąbrowskich", locative = "Dąbrowie Górniczej"),
  centreLat  = 50.3219,
  centreLon  = 19.1876,
)

case object NowySacz extends MajorPolishCity(
  citySlug   = CitySlug("nowy-sacz"),
  cityLabels = CityLabels(nominative = "Nowy Sącz", genitivePlural = "nowosądeckich", locative = "Nowym Sączu"),
  centreLat  = 49.6175,
  centreLon  = 20.7154,
)

case object Slupsk extends MajorPolishCity(
  citySlug   = CitySlug("slupsk"),
  cityLabels = CityLabels(nominative = "Słupsk", genitivePlural = "słupskich", locative = "Słupsku"),
  centreLat  = 54.4641,
  centreLon  = 17.0287,
)

case object JeleniaGora extends MajorPolishCity(
  citySlug   = CitySlug("jelenia-gora"),
  cityLabels = CityLabels(nominative = "Jelenia Góra", genitivePlural = "jeleniogórskich", locative = "Jeleniej Górze"),
  centreLat  = 50.9044,
  centreLon  = 15.7197,
)

case object Przemysl extends MajorPolishCity(
  citySlug   = CitySlug("przemysl"),
  cityLabels = CityLabels(nominative = "Przemyśl", genitivePlural = "przemyskich", locative = "Przemyślu"),
  centreLat  = 49.7838,
  centreLon  = 22.7677,
)

case object Konin extends MajorPolishCity(
  citySlug   = CitySlug("konin"),
  cityLabels = CityLabels(nominative = "Konin", genitivePlural = "konińskich", locative = "Koninie"),
  centreLat  = 52.2230,
  centreLon  = 18.2511,
)
