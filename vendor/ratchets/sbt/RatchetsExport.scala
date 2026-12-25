// The one piece of the ratchets library that runs inside a consumer's build: it writes what the compiler recorded about
// each module (Zinc's relations and APIs) to a plain file, so the measures read that file instead of Zinc's API, whose
// types differ between sbt 1 and sbt 2. Written in syntax both sbt 1 (Scala 2.12) and sbt 2 (Scala 3) compile: keep it
// that way (braces, `_` wildcards, no Scala-3-only or 2.12-only constructs) and keep it small.
//
// Consume: add this file to the build's `project/` sources (the submodule's `sbt/`), then `ratchetsExport` in any JVM
// module writes `<build root>/target/ratchets/<module id>.tsv` (`ratchetsExportTest` the same for its Test configuration,
// `<module id>.test.tsv`). The measures read them back (jvm/.../bytecode/ExportedModule.scala, the format's other half).
// `<configuration> / ratchetsWarnings` writes the warnings that configuration's compile reported to
// `<module id>[.<configuration>].warnings.tsv`, which python/ratchets/scala_warnings.py ratchets per kind and file.

package sbt.internal.inc {

  /** Zinc keeps `Relations.names` (the names each class uses) `private[inc]`. */
  object RatchetsUsedNames {
    def of(relations: Relations): Seq[(String, String)] =
      relations.names.toMultiMap.toSeq.flatMap { case (cls, used) => used.toSeq.map(u => cls -> u.name) }
  }
}

package ratchets.build {

  import sbt._
  import sbt.Keys._

  object RatchetsExport extends AutoPlugin {
    override def trigger = allRequirements
    override def requires = plugins.JvmPlugin

    /** The first line of every export; `read` refuses any other. Bump it with any change to the rows. */
    val Format = "ratchets-export\t1"

    object autoImport {
      val ratchetsExport =
        taskKey[File]("write this module's Compile analysis to <build root>/target/ratchets/<module id>.tsv")
      val ratchetsExportTest =
        taskKey[File]("write this module's Test analysis to <build root>/target/ratchets/<module id>.test.tsv")
      val ratchetsWarnings =
        taskKey[File]("write the warnings of this configuration's compile to <build root>/target/ratchets/<module id>[.<configuration>].warnings.tsv")
    }
    import autoImport._

    override def projectSettings = Seq(
      ratchetsExport := {
        val out = (ThisBuild / baseDirectory).value / "target" / "ratchets" / s"${thisProject.value.id}.tsv"
        write(
          out,
          thisProject.value.id,
          (ThisBuild / baseDirectory).value,
          (Compile / compile).value,
          fileConverter.value,
          Seq((Compile / classDirectory).value))
        out
      },
      ratchetsExportTest := {
        val out = (ThisBuild / baseDirectory).value / "target" / "ratchets" / s"${thisProject.value.id}.test.tsv"
        write(
          out,
          thisProject.value.id,
          (ThisBuild / baseDirectory).value,
          (Test / compile).value,
          fileConverter.value,
          Seq((Test / classDirectory).value))
        out
      }
    ) ++ warningsIn(Compile) ++ warningsIn(Test)

    /** `<configuration> / ratchetsWarnings`: writes the warnings of that configuration's compile (Compile's to
      * `<module id>.warnings.tsv`, any other's to `<module id>.<configuration>.warnings.tsv`); a compile that fails deletes the
      * file and fails the task. Every module has it for Compile
      * and Test; a build that compiles its sources a second time under stricter flags (a `lint` configuration) adds it there. */
    def warningsIn(configuration: Configuration): Seq[Setting[_]] = Seq(
      configuration / ratchetsWarnings := {
        val suffix = if (configuration == Compile) "" else s".${configuration.name}"
        val out = (ThisBuild / baseDirectory).value / "target" / "ratchets" / s"${thisProject.value.id}$suffix.warnings.tsv"
        // a failed compile removes the last one's warnings, so the gate reads no file (could not measure), never stale rows
        (configuration / compile).result.value.toEither match {
          case Right(compiled) =>
            writeWarnings(out, thisProject.value.id, (ThisBuild / baseDirectory).value, compiled, fileConverter.value)
            out
          case Left(failure) =>
            IO.delete(out)
            throw failure
        }
      }
    )

    /** The first line of every warnings file (python/ratchets/scala_warnings.py reads it back and refuses any other). */
    val WarningsFormat = "ratchets-warnings\t1"

    /** Every warning the compiler reported for the module's sources, as Zinc recorded it: Zinc keeps each source's reported
      * problems in its analysis, so a compile with nothing to do still writes the warnings of the last one that compiled it.
      * A `source<TAB><source>` row for each source the analysis holds (what the gate counts as read, and how it tells two
      * files that measured one source apart), then one `warning<TAB><source><TAB><line><TAB><message>` row each: the
      * message's first line, colours stripped and tabs made spaces. No diagnostic code: sbt 2 restores a cached compile's
      * problems without it (measured 2026-12-25: `E198` written by the compile, none by the cache hit after it), and a row
      * must read the same either way. */
    def writeWarnings(out: File, module: String, root: File, compiled: xsbti.compile.CompileAnalysis, converter: xsbti.FileConverter): Unit = {
      val infos = compiled.asInstanceOf[sbt.internal.inc.Analysis].infos.allInfos.toSeq.map { case (ref, info) =>
        (sourceName(ref, root, converter), info)
      }
      val sources = infos.map { case (source, _) => s"source\t$source" }.sorted
      val warnings = infos.flatMap { case (source, info) =>
        distinctWarnings(info.getReportedProblems.toSeq).map(p => warningRow(source, p))
      }.sorted
      val temporary = new File(out.getPath + ".tmp")
      IO.writeLines(temporary, WarningsFormat +: (s"module\t$module" +: (sources ++ warnings)), IO.utf8)
      replace(temporary, out)
    }

    /** The warnings among a source's reported problems, each once. A source that Zinc recompiles in two cycles of one
      * incremental compile (an API change that comes back round to it) has the first cycle's problems reported again by the
      * second: one `throw` counted twice, a whole file at exactly twice its baseline (reproduced 2026-12-25: a source and
      * a mutually-dependent one with inferred result types, one edit). A warning is its line, message and offset, so two
      * warnings on one line with different messages, or one message at two places on a line, both stay. Zinc's analysis
      * holds the problems of the sources it did not recompile, so the file lists every source, not only the recompiled. */
    def distinctWarnings(problems: Seq[xsbti.Problem]): Seq[xsbti.Problem] = {
      def offset(p: xsbti.Problem): Option[Int] = if (p.position.offset.isPresent) Some(p.position.offset.get.intValue) else None
      def line(p: xsbti.Problem): Option[Int] = if (p.position.line.isPresent) Some(p.position.line.get.intValue) else None
      problems.filter(_.severity == xsbti.Severity.Warn).groupBy(p => (line(p), offset(p), p.message)).values.map(_.head).toSeq
    }

    private def warningRow(source: String, problem: xsbti.Problem): String = {
      val line = if (problem.position.line.isPresent) problem.position.line.get.toString else "0"
      val first = problem.message.split("\n", 2).headOption.getOrElse("")
      Seq("warning", source, line, first.replaceAll("\u001b\\[[0-9;]*m", "").replace('\t', ' ').replace('\r', ' ')).mkString("\t")
    }

    /** A source's path from the build root (absolute when outside it). */
    private def sourceName(ref: xsbti.VirtualFileRef, root: File, converter: xsbti.FileConverter): String = {
      val prefix = root.getAbsolutePath + "/"
      val id = ref.id
      val resolved = converter.toPath(ref).toString
      // under `root` (a build whose sbt root sits below the repository, `ThisBuild / baseDirectory` set to the repository)
      if (resolved.startsWith(prefix)) resolved.stripPrefix(prefix)
      else if (id.startsWith("${BASE}/")) id.stripPrefix("${BASE}/")
      else if (id.startsWith(prefix)) id.stripPrefix(prefix)
      else resolved
    }

    def write(
        out: File,
        module: String,
        root: File,
        compiled: xsbti.compile.CompileAnalysis,
        converter: xsbti.FileConverter,
        classDirectories: Seq[File]): Unit = {
      val analysis = compiled.asInstanceOf[sbt.internal.inc.Analysis]
      val relations = analysis.relations
      def source(ref: xsbti.VirtualFileRef): String = sourceName(ref, root, converter)
      val sources = relations.classes.forwardMap.keys.toSeq
      val abstractClasses = analysis.apis.internal.toSeq.collect {
        case (name, analyzed) if isAbstract(analyzed.api().classApi()) => name
      }
      val rows: Seq[Seq[String]] =
        classDirectories.map(d => Seq("class-directory", d.getAbsolutePath)) ++
          sources.flatMap(s => relations.classes.forward(s).toSeq.map(c => Seq("class", source(s), c))) ++
          sources.flatMap(s => relations.products(s).toSeq.map(p => Seq("product", source(s), converter.toPath(p).toString))) ++
          relations.productClassName.all.toSeq.map { case (name, binary) => Seq("binary", name, binary) } ++
          relations.internalClassDep.all.toSeq.map { case (from, to) => Seq("internal", from, to) } ++
          relations.externalClassDep.all.toSeq.map { case (from, to) => Seq("external", from, to) } ++
          abstractClasses.map(c => Seq("abstract", c)) ++
          sbt.internal.inc.RatchetsUsedNames.of(relations).map { case (cls, name) => Seq("uses", cls, name) }
      val lines = rows.map { row =>
        row.foreach(v => if (v.exists(c => c == '\t' || c == '\n')) sys.error(s"ratchetsExport: $v holds a tab or newline"))
        row.mkString("\t")
      }
      val temporary = new File(out.getPath + ".tmp")
      // Zinc's own order, not sorted: a measure that keeps the first of several (a collaborator's example implementation)
      // then reads what it read from Zinc directly
      IO.writeLines(temporary, Format +: (Seq(s"module\t$module") ++ lines), IO.utf8)
      replace(temporary, out)
    }

    /** Puts `temporary` in place of `out` in one rename(2), so a reader opening `out` meanwhile gets the old file or the
      * new one, never none. `IO.move` and a plain `Files.move(REPLACE_EXISTING)` unlink the target first: a consumer's
      * measure read in that gap and threw NoSuchFileException (2026-12-24). Both files sit in one directory, so the
      * atomic rename is always supported. */
    private def replace(temporary: File, out: File): Unit = {
      java.nio.file.Files.move(
        temporary.toPath,
        out.toPath,
        java.nio.file.StandardCopyOption.ATOMIC_MOVE,
        java.nio.file.StandardCopyOption.REPLACE_EXISTING)
      ()
    }

    private def isAbstract(cls: xsbti.api.ClassLike): Boolean =
      cls.definitionType() == xsbti.api.DefinitionType.Trait || cls.modifiers().isAbstract
  }
}
