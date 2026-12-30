package tools

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A class loaded from the AOT cache costs no metaspace; one the cache lacks costs its share. The
 *  JVM counts both in its own perf data — nowhere a JMX bean reaches — so the gauge that shows code
 *  drifting away from the image's class list (`aot-classes.txt`) reads them there. */
class HotSpotPerfDataSpec extends AnyFlatSpec with Matchers {

  "this JVM's perf data" should "count the classes it loaded, and the archived share of them" in {
    val perf     = HotSpotPerfData.own().getOrElse(fail("no hsperfdata for this JVM"))
    val loaded   = perf.long("java.cls.loadedClasses").getOrElse(fail("no java.cls.loadedClasses"))
    val archived = perf.long("java.cls.sharedLoadedClasses").getOrElse(fail("no java.cls.sharedLoadedClasses"))
    archived should be > 0L          // the JDK's own CDS archive serves this test JVM's first classes
    archived should be < loaded      // and the test's own classes come from outside it
    perf.long("no.such.counter") shouldBe None
  }

  it should "read live values, not the ones at the time it opened the file" in {
    val perf   = HotSpotPerfData.own().getOrElse(fail("no hsperfdata for this JVM"))
    val before = perf.long("java.cls.loadedClasses").get
    // A class defined anew by a loader of this test's own: it counts as loaded however often the spec runs in this JVM. A
    // class loaded by name only the first time was loaded already when the mutation runners ran the spec a second time
    // in one JVM (Code reports #13: "17125 was not greater than 17125"), as a JDK class "nothing else loads" had been.
    val fresh  = FreshClass.define()
    perf.long("java.cls.loadedClasses").get should be > before
    fresh.getClassLoader should not be null
  }

  "the per-user temp directory" should "be getconf's answer when it exited cleanly with one, and the reason otherwise" in {
    HotSpotPerfData.perUserDirectory(0, "/var/folders/xy/T/") shouldBe Right(java.nio.file.Paths.get("/var/folders/xy/T/"))
    HotSpotPerfData.perUserDirectory(1, "") shouldBe Left("getconf DARWIN_USER_TEMP_DIR exited 1: no per-user temp directory")
    HotSpotPerfData.perUserDirectory(0, "") shouldBe Left("getconf DARWIN_USER_TEMP_DIR exited 0: no per-user temp directory")
    HotSpotPerfData.perUserDirectory(1, "/ignored").isLeft shouldBe true
  }

  "a file that is no perf data" should "open as none, whether it is missing or holds other bytes" in {
    TempDirectories.within("hsperf-spec") { dir =>
      val other = java.nio.file.Files.write(dir.resolve("not-perf"), Array.fill[Byte](64)(7))
      HotSpotPerfData.open(other) shouldBe None
      HotSpotPerfData.open(dir.resolve("missing")) shouldBe None
    }
  }

  "getconf" should "report a program the machine lacks as the reason, not throw" in {
    val answer = HotSpotPerfData.getconf("no-such-getconf-program-for-this-spec", "DARWIN_USER_TEMP_DIR")
    answer.left.map(_.takeWhile(_ != ':')) shouldBe Left("no-such-getconf-program-for-this-spec DARWIN_USER_TEMP_DIR could not run")
  }

  "a perf data file in either byte order" should "open and read its scalar long counters" in {
    def perfData(order: java.nio.ByteOrder): Array[Byte] = {
      val buffer = java.nio.ByteBuffer.allocate(80).order(java.nio.ByteOrder.BIG_ENDIAN)
      buffer.putInt(0, 0xcafec0c0)
      buffer.put(4, if order == java.nio.ByteOrder.BIG_ENDIAN then 0.toByte else 1.toByte)
      buffer.order(order)
      buffer.putInt(24, 32).putInt(28, 1)              // the entries start at 32; one of them
      buffer.putInt(32, 40).putInt(36, 24).putInt(40, 0) // entry length, name at +24, scalar (vector length 0)
      buffer.put(44, 'J'.toByte).putInt(48, 40)         // a long, its data at +40
      "test.counter".getBytes(java.nio.charset.StandardCharsets.US_ASCII).zipWithIndex.foreach { case (b, i) => buffer.put(56 + i, b) }
      buffer.putLong(72, 42L)
      buffer.array()
    }
    TempDirectories.within("hsperf-spec") { dir =>
      Seq(java.nio.ByteOrder.BIG_ENDIAN, java.nio.ByteOrder.LITTLE_ENDIAN).foreach { order =>
        val file = java.nio.file.Files.write(dir.resolve(order.toString), perfData(order))
        withClue(order.toString) { HotSpotPerfData.open(file).flatMap(_.long("test.counter")) shouldBe Some(42L) }
      }
    }
  }

  "a perf data file whose counter name never ends" should "open as none, as any other file that is no perf data" in {
    val buffer = java.nio.ByteBuffer.allocate(80).order(java.nio.ByteOrder.BIG_ENDIAN)
    buffer.putInt(0, 0xcafec0c0).put(4, 0.toByte)
    buffer.putInt(24, 32).putInt(28, 1)
    buffer.putInt(32, 40).putInt(36, 24).putInt(40, 0).put(44, 'J'.toByte).putInt(48, 40)
    (56 until 80).foreach(buffer.put(_, 'x'.toByte)) // the name runs to the end of the file with no terminating zero
    TempDirectories.within("hsperf-spec") { dir =>
      HotSpotPerfData.open(java.nio.file.Files.write(dir.resolve("unterminated"), buffer.array())) shouldBe None
    }
  }

  "the JVM metrics" should "export how many loaded classes came from the archive" in {
    val registry = new PrometheusRegistry()
    services.metrics.JvmProcessMetrics.register(registry)
    def value(name: String) = registry.scrape().stream().filter(_.getMetadata.getPrometheusName == name).findFirst()
      .map(_.getDataPoints.get(0).asInstanceOf[io.prometheus.metrics.model.snapshots.GaugeSnapshot.GaugeDataPointSnapshot].getValue)
    val archived = value("jvm_classes_archived_loaded").orElseThrow()
    archived should be > 0.0
    archived should be < value("jvm_classes_currently_loaded").orElseThrow()
  }
}

/** A class generated anew for a loader of its own (a proxy), which counts as loaded however often it is asked for. */
private object FreshClass {
  def define(): Class[?] = {
    val loader = new ClassLoader(classOf[HotSpotPerfDataSpec].getClassLoader) {}
    java.lang.reflect.Proxy.newProxyInstance(loader, Array[Class[?]](classOf[Runnable]), (_, _, _) => null).getClass
  }
}
