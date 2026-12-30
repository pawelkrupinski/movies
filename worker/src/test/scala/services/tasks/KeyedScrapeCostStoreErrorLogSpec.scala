package services.tasks

import org.bson.BsonValue
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ScanOutcome, StoreCappedLists, StoreReader}

/** ERROR: a scrape's cost that could not be stored is lost (the cost-spaced phase offsets read it); WorkerErrorLogRate counts the line. */
class KeyedScrapeCostStoreErrorLogSpec extends AnyFlatSpec with Matchers {

  "record" should "log the lost cost at ERROR and not throw" in {
    val failing = new StoreReader[String, Seq[ScrapeCost]] with StoreCappedLists[String] {
      def get(key: String): Option[Seq[ScrapeCost]] = None
      def getAll(keys: Seq[String]): Map[String, Seq[ScrapeCost]] = Map.empty
      def scan(each: Seq[(String, Seq[ScrapeCost])] => Unit): ScanOutcome = ScanOutcome.Complete
      def append(key: String, field: String, element: BsonValue, keep: Int): Unit = throw new RuntimeException("mongo down")
    }
    val store = new KeyedScrapeCostStore(failing) {}
    // the logger is named for the concrete subclass (`Logging`), as the store's production subclass is
    val errors = _root_.tools.LogCapture.errorsThisThread(store.getClass.getName) {
      store.record("Multikino", ScrapeCost(tasks = 3))
    }
    errors shouldBe Seq("scrape cost for Multikino not recorded: mongo down")
  }
}
