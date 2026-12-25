package tools

import java.awt.GraphicsEnvironment
import java.net.{InetAddress, ServerSocket}
import java.nio.file.{Files, Path}

import scala.util.{Try, Using}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What every unit-test JVM must be pinned to. Each module's unit specs run in a JVM of their own, forked by sbt:
 *  project/ForkedTests.scala pins worker's (and every other unit module's), build.sbt pins web's (Play forks it). */
abstract class TestJvmContract extends AnyFlatSpec with Matchers {

  // The share-card and poster specs draw with AWT. On macOS a non-headless JVM
  // that touches AWT registers as a foreground app and steals focus, dragging
  // the user off whatever Space they are on whenever a test run reaches those
  // specs.
  "the test JVM" should "run AWT headless so rendering never grabs desktop focus" in {
    GraphicsEnvironment.isHeadless shouldBe true
  }

  // Twirl's `f"…%.1f"` and friends format with the JVM's default locale. Prod's
  // image (eclipse-temurin) sets `LANG`/`LC_ALL=en_US.UTF-8`, so it renders
  // "6.4"; a dev Mac's `en_PL` rendered "6,4", and the page snapshots flipped
  // between the two from one local run to the next. The pin matches prod.
  it should "format decimals the way production does" in {
    f"${6.4}%.1f" shouldBe "6.4"
  }

  // A forked test JVM reports to the sbt server over loopback: sbt's fork acceptor and ScalaTest's event skeleton
  // listen on `new ServerSocket(0)` and the fork connects to 127.0.0.1:<port>. On macOS a dual-stack (IPv6) wildcard
  // listener is handed the next ephemeral port even when another process's 127.0.0.1 listener holds it, and the
  // connection reaches that process: testUnit waited forever in ScalaTestRunner.done (2026-12-05). The server and the
  // forks are pinned to IPv4 listeners (.jvmopts, ForkedTests.pinnedOptions), which are never handed a held port.
  it should "never listen on a port a loopback listener already holds" in {
    val next = Using.resource(new ServerSocket(0))(_.getLocalPort) + 1
    val held = (next until next + 40).flatMap(port => Try(new ServerSocket(port, 50, InetAddress.getLoopbackAddress)).toOption)
    try Using.resource(new ServerSocket(0))(listener => held.map(_.getLocalPort) should not contain listener.getLocalPort)
    finally held.foreach(_.close())
  }

  // A spec run inside the kept sbt server leaves there whatever it does not release: a scheduler a wiring started
  // pins that run's whole test classloader. Measured 2026-10-19: every worker/Test/test grew the server by ~260 MB of
  // live heap and ~200 MB of metaspace, until a later testUnit in the same server died ("sbt server disconnected").
  // A forked JVM ends with its run. In the server, specs are loaded by one of sbt's own classloaders; in a fork, by
  // the JVM's application classloader.
  it should "be a test JVM of its own, never the sbt server" in {
    getClass.getClassLoader.getClass.getName should not startWith "sbt."
  }

  // A spec's temporary tree (ForkDeathSpec's whole sbt project, CouplingExemptionsWorkflowSpec's tables) written under
  // the per-user $TMPDIR on the boot Data volume is logged by fseventsd: its log directory filled and it ran at 100% CPU
  // for 2.5 days (2026-12-24). Where the no-log cache volume is mounted, the test JVM's temporary files go there
  // (ForkedTests.tempDirOptions); where it is not (CI, Linux), the JVM's default stays.
  it should "keep its temporary files on the cache volume whenever that volume is mounted" in {
    val volume = Path.of("/Volumes/kinowo-cache")
    val made   = Files.createTempDirectory("test-jvm-contract")
    try made.toAbsolutePath.normalize.startsWith(volume) shouldBe Files.isDirectory(volume)
    finally Files.delete(made)
  }
}
