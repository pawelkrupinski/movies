package clients.tools

import models._
import tools.RealHttpFetch
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas._
import services.cinemas.pl._

import scala.util.Try
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Records the art-house / independent "gap" cinemas added for Filmweb parity,
 * each into its own per-cinema fixture directory (replayed by the matching
 * `clients.*` specs). 17 bespoke scrapers + 3 reuses (Kino Wisła via NoveKino,
 * Helios Outlet Park via Helios, Kino CK Lublin via Bilety24). Run:
 *
 *   sbt 'scrapers/Test/runMain clients.tools.RecordGapCinemas'
 */
object RecordGapCinemas {
  private val venueClock = models.VenueClock.system

  def main(args: Array[String]): Unit = {
    val probes = new Probes(new RealHttpFetch())
    probes.firstWaves()
    probes.waveThree()
  }

  private final class Probes(real: RealHttpFetch) {
    private def record(directory: String) = new RecordingHttpFetch(directory, real)
    private def report(label: String)(n: => Int): Unit =
      println(f"$label%-28s ${Try(n).fold(e => s"FAIL ${e.getClass.getSimpleName} ${e.getMessage}", x => s"$x films")}")

    def firstWaves(): Unit = {
      // ── Kraków ──
      report("Kino Pod Baranami")(new KinoPodBaranamiClient(record("kino-pod-baranami"), KinoPodBaranami, today = venueClock.todayInPoland).fetch().size)
      report("Kino Kijów")(new MsiClient(record("kino-kijow"), "https://kupbilet.kijow.pl", KinoKijow, today = venueClock.todayInPoland, monthOrder = MsiClient.MonthOrder.ByDate).fetch().size)
      report("Kino Kika")(new KinoKikaClient(record("kino-kika"), KinoKika).fetch().size)
      report("Kino Agrafka")(new KinoAgrafkaClient(record("kino-agrafka"), KinoAgrafka).fetch().size)
      report("Kino Paradox")(new KinoParadoxClient(record("kino-paradox"), KinoParadox).fetch().size)
      // ── Trójmiasto / Szczecin ──
      report("Cinema1 (Gdańsk)")(new MsiClient(record("cinema1"), "https://bilety.cinemaone.pl", Cinema1Gdansk, today = venueClock.todayInPoland).fetch().size)
      report("Kino Zamek (Szczecin)")(new KinoZamekClient(record("kino-zamek"), KinoZamekSzczecin, today = venueClock.todayInPoland).fetch().size)
      report("Helios Outlet Park")(new HeliosClient(record("helios-outlet-park"), HeliosVenues.SzczecinOutletPark, titles = titleNormalizer, today = venueClock.todayInPoland).fetch().size)
      // ── Łódź ──
      report("Kinematograf (Łódź)")(new KinematografLodzClient(record("kinematograf-lodz"), KinematografLodz, titles = titleNormalizer, today = venueClock.todayInPoland).fetch().size)
      report("NCKF (Łódź)")(new NckfClient(record("nckf"), Nckf, today = venueClock.todayInPoland).fetch().size)
      report("Kino Spójnia (Aleksandrów)")(new KinoSpojniaClient(record("kino-spojnia"), KinoSpojnia).fetch().size)
      report("Kino Ślęża (Sobótka)")(new KinoSlezaClient(record("kino-sleza"), KinoSleza).fetch().size)
      report("Cyfrowe Kino (Środa Śl.)")(new CyfroweKinoClient(record("cyfrowe-kino"), KinoCyfroweKino, titles = titleNormalizer).fetch().size)
      report("Kino Kuźnica (Suchedniów)")(new SystemBiletowyClient(record("visualsoft"), VisualSoftPortal("https://shd.systembiletowy.pl"), KinoKuznica, titles = titleNormalizer).fetch().size)
      // ── Lublin ──
      report("Kino CK Lublin")(new Bilety24Client(record("kino-ck-lublin"), "https://ck-lublin.bilety24.pl", KinoCkLublin, titles = titleNormalizer).fetch().size)
      // ── Częstochowa / Radom ──
      report("OKF Iluzja")(new OkfIluzjaClient(record("okf-iluzja"), OkfIluzja).fetch().size)
      report("MCSW Elektrownia")(new McswElektrowniaCinemaClient(record("mcsw-elektrownia"), McswElektrowniaCinema, today = venueClock.todayInPoland).fetch().size)
      // ── Kielce ──
      report("Kino Fenomen")(new KinoFenomenClient(record("kino-fenomen"), KinoFenomen).fetch().size)
      report("Kino Moskwa")(new KinoMoskwaClient(record("kino-moskwa"), KinoMoskwa, today = venueClock.todayInPoland).fetch().size)
      // ── Toruń / Rzeszów / Gliwice / Zabrze ──
      report("Kino Centrum CSW")(new KinoCentrumCswClient(record("csw-torun"), KinoCentrumCsw).fetch().size)
      report("Kino za Rogiem Cafe")(new KinoZaRogiemCafeClient(record("kzr-cafe"), KinoZaRogiemCafe, today = venueClock.todayInPoland).fetch().size)
      report("Kino Amok")(new KinoAmokClient(record("kino-amok"), KinoAmok, today = venueClock.todayInPoland).fetch().size)
      report("Kino Roma")(new KinoRomaClient(record("kino-roma"), KinoRoma, today = venueClock.todayInPoland).fetch().size)
      // ── Warszawa ──
      report("Kino Wisła")(new NoveKinoClient(record("kino-wisla"), "wisla", KinoWisla).fetch().size)
      // ── MSI-platform venues Filmweb silently stopped carrying ──
      report("Kino GOK (Tychowo)")(new MsiClient(record("kino-gok"), "https://bilety.goktychowo.pl", KinoGOK, today = venueClock.todayInPoland).fetch().size)
      report("Kino MOK Nowa Ruda")(new MsiClient(record("kino-mok-nowa-ruda"), "https://bilety.nowaruda.pl", KinoMOKNowaRuda, today = venueClock.todayInPoland).fetch().size)
      report("Kino Warszawa (Przeworsk)")(new MsiClient(record("kino-warszawa-przeworsk"), "https://bilety-kino.przeworsk.um.gov.pl", KinoWarszawa, today = venueClock.todayInPoland).fetch().size)
      report("Kino Powiśle (Sztum)")(new MsiClient(record("kino-powisle-sztum"), "https://kinosztumbilety.pl", KinoPowisle, today = venueClock.todayInPoland).fetch().size)
    }

    def waveThree(): Unit = {
      // ── Wave 3: more Filmweb-dropped venues, on existing platform clients ──
      report("Kino Centrum (Skarżysko)")(new MsiClient(record("kino-centrum-skarzysko"), "https://bilet-mck.skarzysko.pl", KinoCentrumSkarzyskoKamienna, today = venueClock.todayInPoland).fetch().size)
      report("Nowe Kino Warszawa (Gostynin)")(new MsiClient(record("nowe-kino-warszawa"), "https://bilety.mck-gostynin.pl", KinoNoweKinoWarszawa, today = venueClock.todayInPoland).fetch().size)
      report("Farys (Biecz)")(new SystemBiletowyClient(record("visualsoft"), VisualSoftPortal("https://kfb.systembiletowy.pl"), KinoFarys, titles = titleNormalizer).fetch().size)
      val b24 = "https://www.bilety24.pl/kino/organizator"
      report("Kino CK (Jędrzejów)")(new Bilety24OrganizerClient(record("kino-ck"), s"$b24/centrum-kultury-w-jedrzejowie-1458", KinoCK, titles = titleNormalizer).fetch().size)
      report("Metalowiec (Kraśnik)")(new Bilety24OrganizerClient(record("kino-metalowiec"), s"$b24/centrum-kultury-i-promocji-w-krasniku-1529", KinoMetalowiec, titles = titleNormalizer).fetch().size)
      report("Kino Sokolnia (Słupca)")(new Bilety24OrganizerClient(record("kino-sokolnia"), s"$b24/miejski-dom-kultury-w-slupcy-1423", KinoSokolnia, titles = titleNormalizer).fetch().size)
      // ── Wave 3: bespoke own-site parsers ──
      report("Kino Krapkowice")(new KdkKrapkowiceClient(record("kino-krapkowice"), KinoKrapkowice).fetch().size)
      report("Kino Aurum (Złotoryja)")(new KinoAurumClient(record("kino-aurum"), KinoAurum).fetch().size)
      report("Kino Sokół (Brzozów)")(new KinoSokolBrzozowClient(record("kino-sokol-brzozow"), KinoSokolBrzozow).fetch().size)
      report("Kino Karolinka (Lubliniec)")(new KinoKarolinkaClient(record("kino-karolinka"), KinoKarolinka).fetch().size)
      report("Kino Jedność (Sędziszów)")(new KinoJednoscClient(record("kino-jednosc"), KinoJednosc).fetch().size)
    }
  }
}
