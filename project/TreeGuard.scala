import sbt._
import sbt.Keys._

import scala.sys.process._

/**
 * A test run leaves the source tree as it found it: registers `scripts/sbt-tree-guard` (the sbt twin of
 * run-script-tests' POLLUTE check) on a test configuration. Setup snapshots the checkout's untracked and ignored
 * paths into the root `target/`, Cleanup diffs against it and fails the run naming every path the specs wrote
 * (RecorderChainCaptureSpec / RecorderCharsetCaptureSpec wrote captures into test/resources/fixtures/ for weeks).
 * Only NEW paths count, so a dirty checkout before the run never fires it. The snapshot is left for the next Setup to
 * overwrite: a configuration run twice at once in one sbt (an `all` beside a precheck) finds its snapshot either way.
 */
object TreeGuard {

  def settings(config: Configuration): Seq[Setting[_]] = Seq(
    config / testOptions ++= {
      val root     = (LocalRootProject / baseDirectory).value
      val snapshot = (LocalRootProject / target).value / "tree-guard" / s"${thisProject.value.id}-${config.name}.txt"
      Seq(
        Tests.Setup { () =>
          IO.createDirectory(snapshot.getParentFile)
          run(root, "snapshot", snapshot)
        },
        Tests.Cleanup { () =>
          val stderr = new StringBuilder
          val status = Process(Seq("scripts/sbt-tree-guard", "check", snapshot.getAbsolutePath), root)
            .!(ProcessLogger(_ => (), line => stderr.append(line).append('\n')))
          if (status != 0) throw new MessageOnlyException(stderr.toString.trim)
        }
      )
    }
  )

  private def run(root: File, mode: String, snapshot: File): Unit = {
    val status = Process(Seq("scripts/sbt-tree-guard", mode, snapshot.getAbsolutePath), root).!
    if (status != 0) throw new MessageOnlyException(s"scripts/sbt-tree-guard $mode failed ($status)")
  }
}
