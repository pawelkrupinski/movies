package ratchets.bytecode

import java.io.File
import java.nio.file.{Files, Path}

/** The dead-code finder's model ([[DeadCode]]) read from the build's exports: every compile analysis of the build --
  * each production module's Compile analysis, and as test-side callers every module's Test analysis and the Compile
  * analysis of each test module -- with each production source's class files and text, and the repository's files that
  * name a class to load ([[mentionedText]]).
  */
object DeadCodeAnalysis {

  /** One compile analysis: its module and whether every source in it is test-side. */
  final case class Analysed(module: String, testSide: Boolean, analysis: ExportedModule)

  def model(repo: Path, units: Seq[Analysed]): DeadCode.Model = {
    val sourceNameOf: Map[String, String] =
      units.flatMap(_.analysis.binaries.map { case (sourceName, binaryName) => binaryName -> sourceName }).toMap
    def text(path: String): String = new String(Files.readAllBytes(CouplingAnalysis.pathOf(repo, path)), "UTF-8")
    val sources = units.flatMap { u =>
      val a = u.analysis
      a.classesBySource.map { case (path, names) =>
        val source = DeadCode.Source(u.module, path, u.testSide, names)
        if (!source.production) { if (path.endsWith(".java")) source.copy(text = text(path)) else source }
        else
          source.copy(
            binaries = names.flatMap(n => a.binariesOf.getOrElse(n, Nil).map(_ -> n)).toMap,
            compiled = a.productsBySource
              .getOrElse(path, Nil)
              .map(p => ClassReferences.read(Files.readAllBytes(java.nio.file.Paths.get(p))).withoutBodies),
            text = text(path)
          )
      }
    }
    val dependencies = units.flatMap { u =>
      u.analysis.internalDependencies ++
        u.analysis.externalDependencies.map { case (from, to) => from -> sourceNameOf.getOrElse(to, to) }
    }
    val usedNames = units
      .flatMap(_.analysis.usedNames)
      .groupBy(_._1)
      .map { case (cls, uses) => cls -> uses.map(_._2).toSet }
    DeadCode.Model(sources, dependencies, usedNames)
  }

  /** The text of every file that may name a class to load by reflection or at boot: each module's resources but the
    * migrations (`*.conf`, logback, `META-INF/services`), `k8s/`, `docker/`, `bin/`, `tools/`, the workflows and
    * build.sbt; and the string literals of every Scala source holding a dotted name (a `Class.forName`).
    */
  def mentionedText(repo: Path): String = {
    val listed = new ProcessBuilder("git", "ls-files", "-z").directory(repo.toFile).redirectErrorStream(false).start()
    val output = new String(listed.getInputStream.readAllBytes(), "UTF-8")
    if (listed.waitFor() != 0) throw new IllegalStateException("git ls-files failed")
    val tracked = output.split('\u0000').filter(_.nonEmpty).toSeq
    val named = tracked.filter { p =>
      val resource = p.matches("[^/]+/src/[^/]+/resources/.*") && !p.contains("/db/migration/")
      val deploy = Seq("k8s/", "docker/", "bin/", "tools/", ".github/").exists(p.startsWith)
      (resource || deploy || p == "build.sbt") && !p.endsWith(".sql")
    }
    def read(p: String): String = new String(Files.readAllBytes(repo.resolve(p)), "UTF-8")
    val texts = named.map(repo.resolve).filter(f => Files.isRegularFile(f) && Files.size(f) < 4000000).map(f =>
      new String(Files.readAllBytes(f), "UTF-8"))
    val literals = tracked
      .filter(_.endsWith(".scala"))
      .filter(p => Files.isRegularFile(repo.resolve(p)))
      .flatMap(p => DeadCode.stringLiterals(read(p)))
    (texts ++ literals).mkString("\n")
  }

  /** The method names a library class (a binary name) and its supertypes declare, from the production modules' library
    * jars: what an override of a library method is kept by.
    */
  def libraryMethods(jars: Seq[File]): (String => Set[String], () => Unit) = {
    val loader = new java.net.URLClassLoader(jars.map(_.toURI.toURL).toArray, ClassLoader.getPlatformClassLoader)
    val cache = scala.collection.mutable.Map.empty[String, Set[String]]
    val methods = (binary: String) =>
      cache.getOrElseUpdate(
        binary,
        scala.util.Try(Class.forName(binary, false, loader)).toOption match {
          case None    => Set.empty[String]
          case Some(c) =>
            Iterator
              .unfold[Class[?], Option[Class[?]]](Some(c))(_.map(k => (k, Option(k.getSuperclass))))
              .flatMap(k => allInterfaces(k) + k)
              .flatMap(i => scala.util.Try((i.getDeclaredMethods ++ i.getMethods).map(_.getName).toSeq).getOrElse(Nil))
              .toSet
        }
      )
    (methods, () => loader.close())
  }

  private def allInterfaces(c: Class[?]): Set[Class[?]] =
    c.getInterfaces.toSet.flatMap((i: Class[?]) => allInterfaces(i) + i)
}
