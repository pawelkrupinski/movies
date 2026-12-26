package services.identityprojection

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{VenueSlotFingerprints, VenueSlotMemo}

/** The venue slot fingerprints the store holds are read once, to seed the memo after a boot; a store that cannot be read
 *  seeds nothing, said once. */
class RecordedSlotFingerprintsSpec extends AnyFlatSpec with Matchers {
  private val loggerName = "test.recorded-slot-fingerprints"

  private final class Store(failing: Boolean) extends VenueSlotFingerprints {
    var reads = 0
    def all(): Set[Long] = { reads += 1; if (failing) throw new IllegalStateException("down") else Set(1L, 2L) }
    def update(added: Set[Long], removed: Set[Long]): Unit = ()
  }

  "The first projection after a boot" should "seed the memo from the store once, however many projections follow" in {
    val store    = new Store(failing = false)
    val recorded = new RecordedSlotFingerprints(store, play.api.Logger(loggerName))
    val memo     = new VenueSlotMemo
    recorded.seed(memo)
    recorded.seed(memo)
    store.reads shouldBe 1
  }

  it should "say the store could not be read, and build every slot" in {
    val store    = new Store(failing = true)
    val recorded = new RecordedSlotFingerprints(store, play.api.Logger(loggerName))
    val warned   = tools.LogCapture.capture(loggerName, Some(Level.INFO))(recorded.seed(new VenueSlotMemo)).map(e => (e.getLevel.toString, e.getFormattedMessage))
    warned shouldBe Seq(("WARN", "identity projection: reading the venue slot fingerprints failed; the first projection builds every slot"))
    recorded.seed(new VenueSlotMemo)
    store.reads shouldBe 1
  }
}
