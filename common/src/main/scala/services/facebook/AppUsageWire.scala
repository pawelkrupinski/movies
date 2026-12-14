package services.facebook

import play.api.libs.functional.syntax.*
import play.api.libs.json.Reads
import tools.WireReads.lenient

/** The `X-App-Usage` header as Facebook sends it: each documented percentage, none when absent or no whole number; a
 *  header that is no object is none of it. */
final case class AppUsageWire(callCount: Option[Int], totalTime: Option[Int], totalCputime: Option[Int]) {
  def percentages: Seq[Int] = Seq(callCount, totalTime, totalCputime).flatten
}
object AppUsageWire {
  given Reads[AppUsageWire] = Reads.JsObjectReads.andThen(
    (lenient[Int]("call_count") and lenient[Int]("total_time") and lenient[Int]("total_cputime"))(AppUsageWire.apply))
}
