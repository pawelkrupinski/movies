package tools

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*

import kinowo.build.{ClassReferences, MixedEffects}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** The Scala `mixed` measure's effect sites (project/MixedEffects.scala), read from the fixture's class files
 *  (tools.mixedfixture, compiled into this test configuration): every call performing IO, on its line, outside the
 *  adapters and composition roots. */
class MixedEffectsSpec extends AnyFlatSpec with Matchers {

  private val fixture = "tools.mixedfixture"
  private val path = "common/src/test/scala/tools/mixedfixture/Shapes.scala"
  private lazy val source = {
    val dir = Paths.get(getClass.getResource("/" + fixture.replace('.', '/')).toURI)
    MixedEffects.Source(path, Files.list(dir).iterator.asScala.toSeq.filter(_.toString.endsWith(".class")).map(p => ClassReferences.read(Files.readAllBytes(p))))
  }
  /** The fixture's lines marked `// site: <what>`, by what. */
  private lazy val marked: Map[String, Int] = {
    // the test runs in the module's directory or the repository's
    val file = Seq(Paths.get(path), Paths.get(path.stripPrefix("common/"))).find(Files.exists(_)).get
    Files.readAllLines(file).asScala.zipWithIndex.collect { case (line, i) if line.contains("// site: ") => line.split("// site: ")(1).trim -> (i + 1) }.toMap
  }
  private lazy val sites = MixedEffects.sites(Seq(source), Nil)

  "an effect site" should "be every call reaching IO outside an adapter: through a port, in a lambda, in an orchestrator, a direct touch" in {
    thePoint {
      sites.map(_.line).toSet shouldBe marked.values.toSet
      sites.find(_.line == marked("port")).map(_.reaches) shouldBe Some(s"$fixture.ClockStamps#now -> java.time.Clock#instant")
      sites.find(_.line == marked("direct")).map(_.reaches) shouldBe Some("java.nio.file.Files#exists")
      sites.find(_.line == marked("lambda")).map(_.method) shouldBe Some(s"$fixture.MixedRefresher#stamped$$$$anonfun$$1")
    }
  }

  it should "name its entry: the adapter's method it reads through, else the last production method, else the IO call itself" in {
    sites.find(_.line == marked("port")).map(_.entry) shouldBe Some(s"$fixture.ClockStamps#now")
    sites.find(_.line == marked("direct")).map(_.entry) shouldBe Some("java.nio.file.Files#exists")
    sites.find(_.line == marked("stamping")).map(_.stamping) shouldBe Some(true)
    sites.find(_.line == marked("port")).map(_.stamping) shouldBe Some(false)
    val adapter = Set("a.MongoRepo")
    thePoint {
      MixedEffects.entryOf("a.Helper#load -> a.MongoRepo#find -> a.MongoRepo#run -> com.mongodb.X#y", adapter) shouldBe "a.MongoRepo#find"
      MixedEffects.entryOf("a.Helper#load -> a.Other#read -> java.nio.file.Files#readAllBytes", adapter) shouldBe "a.Other#read"
      MixedEffects.entryOf("java.lang.System#getenv", adapter) shouldBe "java.lang.System#getenv"
    }
  }

  it should "leave out the adapter (a port's implementation doing IO itself), the pure decision and logging" in {
    thePoint {
      MixedEffects.adapters(Seq(source), Nil) shouldBe Set(s"$fixture.ClockStamps", s"$fixture.FileJournal", s"$fixture.RelayClock")
      sites.map(_.method).filter(m => m.contains("ClockStamps") || m.contains("Refresh$") || m.contains("Noted")) shouldBe empty
    }
  }

  it should "take a type implementing only a lifecycle trait (start, stop, close) for no adapter, its IO a site" in {
    thePoint {
      MixedEffects.adapters(Seq(source), Nil) should not contain s"$fixture.Ticking"
      sites.find(_.line == marked("lifecycle only")).map(_.method) shouldBe Some(s"$fixture.Ticking#tick")
    }
  }

  "a by-name argument" should "be charged where it is evaluated, never where its closure is built" in {
    thePoint {
      sites.find(_.line == marked("evaluated")).map(_.reaches.split(" -> ").last.stripSuffix("()")) shouldBe Some("java.time.Clock#instant")
      sites.find(_.line == marked("evaluated")).map(_.method) shouldBe Some(s"$fixture.Dated#stamp")
      sites.filter(_.method.contains("Dating")) shouldBe empty
    }
  }

  "a by-name argument of a method" should "stay its caller's, as a library combinator's does" in {
    thePoint {
      sites.find(_.line == marked("method argument")).map(_.method) shouldBe Some(s"$fixture.Guarding$$#guardedAt$$$$anonfun$$1")
    }
  }

  "a task handed to a SerialRunner" should "be charged to the method defining it, beside a thunk the built object evaluates" in {
    thePoint {
      sites.find(_.line == marked("task")).map(_.method) shouldBe Some(s"$fixture.Tasked$$#refresh$$$$anonfun$$1")
      sites.find(_.line == marked("task beside thunk")).map(_.method) shouldBe Some(s"$fixture.TaskedAndDated$$#build$$$$anonfun$$2")
      sites.filter(_.method.contains("TaskedAndDated")).map(_.line) shouldBe Seq(marked("task beside thunk"))
    }
  }

  "handing a task to an executor" should "be no site: the task's body is, charged where its lambda is defined, once" in {
    val on = (what: String) => sites.filter(_.line == marked(what)).map(_.method)
    thePoint {
      on("executed") shouldBe Seq(s"$fixture.Handed$$#executed$$$$anonfun$$1")
      on("anonymous") shouldBe Seq(s"$fixture.Handed$$$$anon$$1#run")
      on("async") shouldBe Seq(s"$fixture.Handed$$#asynchronous$$$$anonfun$$1")
      sites.filter(_.method.contains("Handed$#plain")) shouldBe empty
    }
  }

  "a site in a task handed to a scheduler" should "say so: `body` in the task, `through` for the call that arms it, empty elsewhere" in {
    val task = (what: String) => sites.find(_.line == marked(what)).map(_.task)
    thePoint {
      task("executed") shouldBe Some("body")
      task("anonymous") shouldBe Some("body")
      task("arming") shouldBe Some("through")
      task("async") shouldBe Some("")
      task("port") shouldBe Some("")
    }
  }

  "a run handed to a PeriodicLoop" should "be a task of its own like a Runnable, though a function value; a by-name argument of another method is not" in {
    val task = (what: String) => sites.find(_.line == marked(what)).map(_.task)
    thePoint {
      task("looped") shouldBe Some("body")
      task("method argument") shouldBe Some("")
    }
  }

  "a lazy val" should "be read as an effect only when it runs a lambda, never when it only builds one for a production class" in {
    thePoint {
      sites.filter(s => s.method.contains("useBuilt") || s.method.contains("useMixed")) shouldBe empty
      sites.find(_.line == marked("trait lazy built")).map(_.method) should not be empty
      sites.find(_.line == marked("lazy built")).map(_.method) should not be empty
      sites.find(_.line == marked("lazy ran read")).map(_.method) shouldBe Some(s"$fixture.Lazily#useRan")
    }
  }

  "a call of a collaborator's pure method" should "be no site although the collaborator does IO in another method" in {
    thePoint {
      sites.filter(_.method.contains("Reducing")) shouldBe empty
      sites.find(_.line == marked("collaborator's own IO")).map(_.method) shouldBe Some(s"$fixture.FileScraping#fetch")
    }
  }

  "an eager argument" should "stay charged to its caller" in {
    thePoint {
      sites.find(_.line == marked("eager")).map(_.method) shouldBe Some(s"$fixture.Eager$$#at")
    }
  }

  "an adapter row" should "name a source or a directory, for the language scala only" in {
    val rows = MixedEffects.adapterRows(Seq("adapter\tscala\tlib/a/\tstorage", "adapter\tpy\tscripts/x.py\tfiles", "# adapter\tscala\tx"))
    thePoint {
      rows shouldBe Seq("lib/a/")
      MixedEffects.adapterRow("lib/a/B.scala", rows) shouldBe true
      MixedEffects.adapterRow("lib/ab/B.scala", rows) shouldBe false
      MixedEffects.sites(Seq(source), Seq(path)) shouldBe empty
    }
  }

  "a composition root" should "be a type of the modules packages or AppLoader" in {
    thePoint {
      Seq("modules.Wiring", "modules.wiring.Roots", "AppLoader", "loader.AppLoader").map(MixedEffects.isRoot) shouldBe Seq(true, true, true, true)
      Seq("services.modules.X", "services.AppLoaderish", "modulesx.Y").map(MixedEffects.isRoot) shouldBe Seq(false, false, false)
    }
  }

  "a driver call" should "be IO only when it runs a request, never a value it builds or reads" in {
    thePoint {
      Seq("org.mongodb.scala.MongoCollection#find", "org.mongodb.scala.ObservableImplicits$SingleObservableFuture#toFuture()",
        "java.net.http.HttpClient#send", "play.api.libs.ws.StandaloneWSRequest#get", "java.nio.file.Files#readAllBytes")
        .filterNot(MixedEffects.isIo) shouldBe empty
      Seq("org.mongodb.scala.model.Filters$#eq", "org.mongodb.scala.MongoCollection#namespace", "org.mongodb.scala.MongoDatabase#getCollection",
        "com.mongodb.MongoException#hasErrorLabel", "java.net.http.HttpResponse#body", "play.api.libs.ws.StandaloneWSRequest#withHttpHeaders",
        "org.slf4j.Logger#info", "io.prometheus.metrics.core.metrics.Counter#inc").filter(MixedEffects.isIo) shouldBe empty
    }
  }

  "a call" should "never run a sibling's constructor, nor an ancestor's method its receiver type overrides" in {
    thePoint {
      sites.filter(s => s.method.contains("PureChild") || s.method.contains("Dispatching")) shouldBe empty
      marked.keys should contain allOf ("sibling constructor", "overridden base")
    }
  }

  "a site's operands" should "name the local, the field or the constant a call reads, and leave a computed value unresolved" in {
    val operands = (what: String) => sites.find(_.line == marked(what)).map(_.operands.split(",", -1).head)
    thePoint {
      operands("operand local") shouldBe Some("L:path")
      operands("operand local again") shouldBe Some("L:path")
      operands("operand first of two") shouldBe Some("L:path")
      operands("operand second of two") shouldBe Some("L:file")
      operands("operand field") shouldBe Some("L:this.root")
      operands("operand beside field") shouldBe Some("L:path")
      sites.find(_.line == marked("operand computed")).map(_.operands) shouldBe Some("")
    }
  }

  it should "name a captured local by its source name: the compiler's renamed copies of one local are one local" in {
    thePoint {
      operands2("operand captured first") shouldBe Some("L:path")
      operands2("operand captured second") shouldBe Some("L:path")
      operands2("operand captured path") shouldBe Some("L:path")
      operands2("operand captured file") shouldBe Some("L:file")
    }
  }

  private def operands2(what: String) = sites.find(_.line == marked(what)).map(_.operands.split(",", -1).head)

  // THE CONSTRUCTION MEASURE (MixedEffects.constructionSites): the IO reached while an object or class is built
  private val built = "tools.constructionfixture"
  private val builtPath = "common/src/test/scala/tools/constructionfixture/Built.scala"
  private lazy val builtSource = {
    val dir = Paths.get(getClass.getResource("/" + built.replace('.', '/')).toURI)
    MixedEffects.Source(builtPath, Files.list(dir).iterator.asScala.toSeq.filter(_.toString.endsWith(".class")).map(p => ClassReferences.read(Files.readAllBytes(p))))
  }
  private lazy val builtMarked: Map[String, Int] = {
    val file = Seq(Paths.get(builtPath), Paths.get(builtPath.stripPrefix("common/"))).find(Files.exists(_)).get
    Files.readAllLines(file).asScala.zipWithIndex.collect { case (line, i) if line.contains("// built: ") => line.split("// built: ")(1).trim -> (i + 1) }.toMap
  }
  private lazy val constructions = MixedEffects.constructionSites(Seq(builtSource), Nil)
  private def builtAt(what: String): Seq[String] = constructions.filter(_.line == builtMarked(what)).map(_.typeName.stripPrefix(built + "."))

  "a construction site" should "be every IO a type's body reaches, on its line, and nothing else" in {
    thePoint {
      constructions.map(_.line).toSet shouldBe builtMarked.values.toSet
    }
  }

  it should "be a class body's val, an object's body, a private method or a forced lazy val the body calls" in {
    thePoint {
      builtAt("class val") shouldBe Seq("ClockAtBirth")
      builtAt("object val") shouldBe Seq("FilesAtLoad$")
      builtAt("through a method") shouldBe Seq("LoadsInBody")
      builtAt("forced lazy") shouldBe Seq("ForcesLazy")
      constructions.find(_.line == builtMarked("through a method")).map(_.reaches.split(" -> ").last.stripSuffix("()")) shouldBe
        Some("java.nio.file.Files#readAllLines")
    }
  }

  it should "be a lambda a combinator runs at once, a pool started, a warning logged, another type built" in {
    thePoint {
      builtAt("combinator lambda") shouldBe Seq("MapsAtBirth")
      builtAt("pool") shouldBe Seq("PoolAtBirth")
      builtAt("warn log") shouldBe Seq("WarnsAtLoad$")
      builtAt("built class") shouldBe Seq("BuildsClocked")
      builtAt("adapter's method") shouldBe Seq("AsksSizes")
    }
  }

  it should "charge a trait's or a parent's body to that type once, never to the classes extending it" in {
    thePoint {
      builtAt("trait body") shouldBe Seq("StampedAtMix")
      builtAt("parent body") shouldBe Seq("ExistsAtBirth")
      constructions.map(_.typeName.stripPrefix(built + ".")).filter(t => t == "MixesStamped" || t == "ExistsChild") shouldBe empty
    }
  }

  it should "leave out a lazy val never forced, a kept lambda, a method, a kept by-name or lambda, an anonymous class, an adapter built, info logging" in {
    val none = Set("LazyOnly", "KeepsReader", "KeepsSizer$", "BuildsKeeper", "ReadsOnCall", "Later", "BuildsLater", "MakesAnonymous$", "FileSizes", "BuildsSizes", "Pairing", "BuildsPairing", "PairsAtBirth", "TaskAtBirth", "ReturnsReader")
    thePoint {
      constructions.map(_.typeName.stripPrefix(built + ".")).filter(t => none(t) || t.contains("$anon")) shouldBe empty
      constructions.filter(_.typeName.endsWith("WarnsAtLoad$")).map(_.line) shouldBe Seq(builtMarked("warn log"))
    }
  }

  it should "leave out the composition roots and an adapter row's sources" in {
    thePoint {
      MixedEffects.constructionSites(Seq(builtSource), Seq(builtPath)) shouldBe empty
    }
  }
}
