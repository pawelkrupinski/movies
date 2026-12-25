package tools.costs

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{LogCapture, ScratchDirectories}
import tools.ThePoint.thePoint

class PerformanceBudgetReportSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  "a budget report that cannot be written" should "say so at WARN rather than lose the figure silently" in {
    // Its parent is a plain file, so the report's directory cannot be made.
    val report = PerformanceBudget.Report(tempFile("budget-report-parent", ".txt").resolve("budgets.tsv"))
    val events = LogCapture.thisThread(classOf[PerformanceBudget.Report].getName)(
      report.record(PerformanceBudget.operations("unwritable-figure", 3), 2))
    thePoint {
      events.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage).exists(_.contains("unwritable-figure")) shouldBe true
    }
  }
}
