package ratchets.bytecode

/** DEAD-CODE CANDIDATES (`deadCode`, bin/dead-code; ported from the earlier standalone tool): production classes, objects and
  * methods nothing calls, read from Zinc's own record of every compile analysis -- production, tests, the `*_it`,
  * `*_e2e`, smoke and post-deploy modules and the test kits -- and from the production class files: a source's classes'
  * uses of each other (which Zinc does not record, `Coupling.sameFileEdges`) and each class's declared methods
  * (`ClassReferences.Shape`). A report for a person to verify, never a gate.
  *
  *   - A top-level class or object of a production module's `src/main` is UNREFERENCED when no other top-level class of
  *     any analysis depends on it; TEST-ONLY when only test-side classes (a test configuration's, or a test module's:
  *     [[Source.testSide]]) do.
  *   - A method a production class file declares public -- a Scala public, protected or package-qualified `def`; not a
  *     field's accessor, a synthetic or bridge method, or a name holding `$` (a default argument, a derived instance, a
  *     private one mangled) -- is UNCALLED when no compiled class uses its NAME (Zinc's used names), TEST-ONLY when
  *     only test-side classes do. Matching by name is conservative: an unrelated method of the same name keeps it
  *     alive, never the other way round, and an override is alive whenever its parent's method is called. A class's own
  *     uses count: a method called only inside its class is alive.
  *
  * Entry points are never candidates ([[EntryPoints]]): a class with a `main` or extending `scala.App`, a class a
  * non-Scala file of the repository names (`*.conf`, logback, `META-INF/services`, `k8s/`, `docker/`, `bin/`, the
  * workflows, build.sbt: `mentioned`) or a Scala string literal names (a `Class.forName`), kept as classes with their
  * methods still read; the methods the compiler or a framework calls by convention ([[Conventional]]), those a library
  * supertype declares (`libraryMethods`: Quartz's `execute`, a logback appender's `append`), an anonymous class's, a
  * `@targetName`'d one; and EVERY given or implicit definition and implicit class (by name, in its source:
  * [[implicitNames]]), since Zinc records an implicit search's result no more reliably than a reflective load: a codec,
  * a PureConfig reader or a Quill encoding is live until a person proves it is not. A method of an unreferenced class
  * is reported with its class, not on its own.
  */
object DeadCode {

  /** One candidate: `class` or `method`, `unreferenced` or `test-only`, its full name, module and source. */
  final case class Candidate(kind: String, verdict: String, name: String, module: String, source: String) derives CanEqual {
    def row: String = s"$kind\t$verdict\t$name\t$module\t$source"
  }

  /** One compiled source: its module, its path from the repository root, whether it is test-side (a test
    * configuration's or a test module's), its class names as Zinc records them (`a.Outer.Inner`), its classes' binary
    * names -> source names, its class files (a production source's only) and its text (a production or a Java source's:
    * Zinc records no used names for Java, so its identifiers stand in for them).
    */
  final case class Source(
      module: String,
      path: String,
      side: SourceSide,
      names: Seq[String],
      binaries: Map[String, String] = Map.empty,
      compiled: Seq[ClassReferences.Compiled] = Nil,
      text: String = "") {
    def testSide: Boolean = side == SourceSide.Test
    def production: Boolean = !testSide && path.startsWith(s"$module/src/main/")
  }

  /** Which side of the build a source is on: the production code, or the tests that use it. */
  enum SourceSide derives CanEqual { case Main, Test }

  /** Every analysis read: its sources, its class -> class dependencies (source names; another module's class mapped
    * back to its source name) and each class's used names.
    */
  final case class Model(sources: Seq[Source], dependencies: Seq[(String, String)], usedNames: Map[String, Set[String]])

  /** What was found and what was read: the coverage line's numbers. */
  final case class Found(candidates: Seq[Candidate], coverage: Coverage)

  final case class Coverage(
      modules: Int,
      sources: Int,
      classes: Int,
      methods: Int,
      entryClasses: Int,
      implicitMethods: Int) derives CanEqual {
    def line: String =
      s"# coverage: $classes production classes and $methods public methods scanned in $modules modules " +
        s"($sources production sources); $entryClasses entry-point classes and $implicitMethods given/implicit " +
        "definitions kept as live"
  }

  /** What makes a class or method an entry point: the repository's non-Scala files' and string literals' mentions, and
    * the method names a library class (a binary name) and its supertypes declare -- an override of one is the library's
    * to call, never a call Zinc records.
    */
  final case class EntryPoints(mentioned: String => Boolean, libraryMethods: String => Set[String])

  /** Methods the compiler synthesises or a framework or the language calls by name, never by a call Zinc records. */
  val Conventional: Set[String] = Set(
    "main",
    "apply",
    "unapply",
    "unapplySeq",
    "copy",
    "equals",
    "hashCode",
    "toString",
    "canEqual",
    "productArity",
    "productElement",
    "productElementName",
    "productElementNames",
    "productPrefix",
    "productIterator",
    "fromProduct",
    "ordinal",
    "values",
    "valueOf",
    "fromOrdinal",
    "writeReplace",
    "readResolve",
    "finalize",
    "clone",
    "<init>",
    "<clinit>"
  )

  final private case class Owner(top: String, module: String, source: String, production: Boolean, testSide: Boolean)

  /** What reading the sources gives: each class name's owner, the top-level classes a production source's classes use
    * of each other, and every production class file with its owner and source.
    */
  final private case class Ownership(
      owner: Map[String, Owner],
      sameFile: Set[(String, String)],
      classFiles: Seq[(ClassReferences.Compiled, Owner, Source)])

  /** Who uses a key: (production or generated, test-side); a key nobody uses is (false, false). */
  private type Users = Map[String, (Boolean, Boolean)]

  def find(model: Model, entryPoints: EntryPoints): Found = {
    val ownership = ownershipOf(model)
    val users = usersOf(ownership.sameFile.toSeq.map { case (_, to) => to -> false } ++ classUses(model, ownership.owner))
    val nameUsers = usersOf(nameUses(model, ownership.owner))
    val classFiles = ownership.classFiles
    val implicitOf: Map[String, Set[String]] =
      classFiles.map(_._3).distinct.map(s => s.path -> implicitNames(s.text)).toMap
    val tops = model.sources
      .filter(_.production)
      .flatMap { s =>
        Coupling.topLevel(s.names.toSet.map(Coupling.normalize)).values.toSet.map(t => t -> s)
      }
      .distinct
    val hasMain = classFiles.collect {
      case (c, o, _) if c.shape.methods.exists(_.name == "main") || c.shape.interfaces.contains("scala.App") => o.top
    }.toSet
    // a top-level `$package` object holds a file's top-level definitions: read by its methods, never as a class; an
    // implicit or given object is live as every implicit is
    val entry: ((String, Source)) => Boolean = { case (top, s) =>
      entryPoints.mentioned(top) || hasMain(top) || top.endsWith("$package") || implicitOf
        .getOrElse(s.path, Set.empty)(simple(top))
    }
    val entries = tops.filter(entry).map(_._1).toSet
    val classes = tops.filterNot(entry).flatMap { case (top, s) =>
      verdict(users.getOrElse(top, NoUsers)).map(v => Candidate("class", v, top, s.module, s.path))
    }
    val methods = methodsOf(classFiles, classes.map(_.name).toSet, nameUsers, implicitOf, entryPoints)
    val found = (classes ++ methods.candidates).distinct.sortBy(c => (c.kind, c.verdict, c.name))
    Found(
      found,
      Coverage(
        modules = model.sources.filter(_.production).map(_.module).distinct.size,
        sources = model.sources.count(_.production),
        classes = tops.size,
        methods = methods.scanned,
        entryClasses = entries.size,
        implicitMethods = methods.implicitKept
      )
    )
  }

  private val NoUsers = (false, false)

  private def simple(top: String): String = top.substring(top.lastIndexOf('.') + 1)

  private def usersOf(uses: Iterable[(String, Boolean)]): Users =
    uses.groupMapReduce(_._1)(use => if (use._2) (false, true) else (true, false))((a, b) => (a._1 || b._1, a._2 || b._2))

  /** Each source's names' owners, and each production source's class files and same-file uses. */
  private def ownershipOf(model: Model): Ownership = {
    val read = model.sources.map(readSource)
    Ownership(read.flatMap(_.owner).toMap, read.flatMap(_.sameFile).toSet, read.flatMap(_.classFiles))
  }

  final private case class SourceRead(
      owner: Seq[(String, Owner)],
      sameFile: Set[(String, String)],
      classFiles: Seq[(ClassReferences.Compiled, Owner, Source)])

  private def readSource(source: Source): SourceRead = {
    val tops = Coupling.topLevel(source.names.toSet.map(Coupling.normalize))
    val owner =
      source.names.map(n => n -> Owner(tops(Coupling.normalize(n)), source.module, source.path, source.production, source.testSide))
    if (!source.production) SourceRead(owner, Set.empty, Nil)
    else {
      val binaryTops = source.binaries.flatMap { case (binary, name) =>
        tops.get(Coupling.normalize(name)).map(binary -> _)
      }
      // each class file to the top-level class it folds into (a nested, companion or anonymous class to its own)
      val classFiles = source.compiled.flatMap { c =>
        Coupling.foldBinary(c.name, binaryTops).map { top =>
          (c, Owner(top, source.module, source.path, production = true, testSide = false), source)
        }
      }
      SourceRead(owner, sameFileUses(source, tops.values.toSet, binaryTops), classFiles)
    }
  }

  /** The top-level classes (their `source.path -> top` pairs' second halves) a production source's classes use of each
    * other: from its class files, and an inline macro (a Quill quotation) may leave no trace of a type in the class
    * files, so a sibling's use of it in the text counts too.
    */
  private def sameFileUses(source: Source, tops: Set[String], binaryTops: Map[String, String]): Set[(String, String)] =
    if (tops.size > 1)
      Coupling.sameFileEdges(source.compiled, binaryTops) ++ tops.filter(t => referencedInText(source.text, t)).map(t => source.path -> t)
    else Set.empty

  /** Each top-level class a class of another top-level class depends on, with whether the dependent is test-side. */
  private def classUses(model: Model, owner: Map[String, Owner]): Seq[(String, Boolean)] =
    model.dependencies.flatMap { case (from, to) =>
      (owner.get(from), owner.get(to)) match {
        case (Some(f), Some(t)) if f.top != t.top => Some(t.top -> f.testSide)
        case _                                    => None
      }
    }

  /** Each used name with whether its user is test-side. Zinc records no used names for a Java source: every identifier
    * its text holds but a method's declaration counts.
    */
  private def nameUses(model: Model, owner: Map[String, Owner]): Seq[(String, Boolean)] =
    model.usedNames.toSeq.flatMap { case (cls, used) =>
      val testSide = owner.get(cls).forall(_.testSide)
      used.map(_ -> testSide)
    } ++ model.sources.filter(_.path.endsWith(".java")).flatMap(s => javaUses(s.text).map(_ -> s.testSide))

  final private case class MethodsRead(candidates: Seq[Candidate], scanned: Int, implicitKept: Int)

  /** The public methods no class uses: of each production class file whose top-level class is live (`dead`: the
    * unreferenced and test-only classes, reported with their classes, not on their own) but an anonymous class's.
    */
  private def methodsOf(
      classFiles: Seq[(ClassReferences.Compiled, Owner, Source)],
      dead: Set[String],
      nameUsers: Users,
      implicitOf: Map[String, Set[String]],
      entryPoints: EntryPoints): MethodsRead = {
    val supertypes = Supertypes(classFiles.map { case (c, _, _) => c.name -> c }.toMap, entryPoints)
    val reads = classFiles.map { case (c, o, s) =>
      if (dead(o.top) || c.name.contains("$anon")) MethodsRead(Nil, 0, 0)
      else classMethods(c, o, s, supertypes, implicitOf(s.path), nameUsers)
    }
    MethodsRead(reads.flatMap(_.candidates), reads.map(_.scanned).sum, reads.map(_.implicitKept).sum)
  }

  private def classMethods(
      c: ClassReferences.Compiled,
      o: Owner,
      s: Source,
      supertypes: Supertypes,
      implicits: Set[String],
      nameUsers: Users): MethodsRead = {
    val accessors = c.shape.fields.map(f => LazyField.replaceFirstIn(f.name, "")).toSet
    lazy val inherited = supertypes.inheritedMethods(c.name)
    // a `@targetName("x")` method is `x` in its class file and its source name to every caller
    lazy val renamed = TargetName.findAllMatchIn(s.text).map(_.group(1)).toSet
    // a companion class's static forwarders mirror its object's methods, which are read on the object itself
    val forwarders = supertypes.isOwn(c.name + "$")
    val declared = c.shape.methods.collect {
      case m
          if isDeclared(m.name, m.flags) && !(forwarders && (m.flags & Static) != 0) && !accessors(m.name) &&
            !inherited(m.name) && !renamed(m.name) =>
        m.name
    }.distinct
    val (kept, read) = declared.partition(m => implicits(m) || m.startsWith("given_"))
    val candidates = read.flatMap(m =>
      verdict(nameUsers.getOrElse(m, NoUsers)).map(v =>
        Candidate("method", v, s"${Coupling.normalize(c.name)}.$m", o.module, o.source)))
    MethodsRead(candidates, declared.size, kept.size)
  }

  /** The class files of our own classes by binary name, and what their supertypes declare. */
  final private case class Supertypes(byBinary: Map[String, ClassReferences.Compiled], entryPoints: EntryPoints) {
    def isOwn(binary: String): Boolean = byBinary.contains(binary)

    /** The methods a library supertype of `name` declares (its override is the library's to call) and those our own
      * supertypes declare: a trait's method is reported on the trait, not on each class that carries its mixin
      * forwarder.
      */
    def inheritedMethods(name: String): Set[String] =
      (librarySupers(name, Set.empty) - "java.lang.Object").flatMap(entryPoints.libraryMethods) ++
        ownSuperMethods(name, Set.empty)

    // the library supertypes of a class: walked up through our own classes' superclasses and interfaces
    private def librarySupers(name: String, seen: Set[String]): Set[String] =
      if (seen(name)) Set.empty
      else
        byBinary.get(name) match {
          case None    => Set(name)
          case Some(c) =>
            (c.shape.superName +: c.shape.interfaces)
              .filter(_.nonEmpty)
              .toSet
              .flatMap((p: String) => librarySupers(p, seen + name))
        }

    // `name` is one of our own classes: inheritedMethods is asked of a class of `byBinary`, and the recursion only follows
    // supertypes `byBinary` holds
    private def ownSuperMethods(name: String, seen: Set[String]): Set[String] = {
      val c = byBinary(name)
      (c.shape.superName +: c.shape.interfaces)
        .filter(p => p.nonEmpty && !seen(p) && byBinary.contains(p))
        .toSet
        .flatMap((p: String) => byBinary(p).shape.methods.map(_.name).toSet ++ ownSuperMethods(p, seen + name))
    }
  }

  /** Whether `text` names the top-level class `top` other than where it is defined (`class X`, `object X`). */
  def referencedInText(text: String, top: String): Boolean = {
    val simple = java.util.regex.Pattern.quote(top.substring(top.lastIndexOf('.') + 1))
    s"""(?<!\\b(?:class|object|trait|enum)\\s{1,20})\\b$simple\\b""".r.findFirstIn(text).nonEmpty
  }

  private def verdict(used: (Boolean, Boolean)): Option[String] = used match {
    case (true, _)      => None
    case (false, true)  => Some("test-only")
    case (false, false) => Some("unreferenced")
  }

  private val Static = 0x0008
  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r
  // a method's declaration: a type (not a keyword that precedes a call) then the name then `(`
  private val JavaDeclaration =
    """(?<![\w$.])(?!(?:return|new|throw|else|case|yield|await)\b)[\w$<>\[\]?.]+\s+([A-Za-z_][A-Za-z0-9_]*)\s*\(""".r

  /** The names a Java source uses: its identifiers but where it declares a method (`public void send() {`). */
  def javaUses(text: String): Seq[String] = {
    val declared = JavaDeclaration.findAllMatchIn(text).map(_.start(1)).toSet
    Identifier.findAllMatchIn(text).filterNot(m => declared(m.start)).map(_.matched).toSeq
  }
  private val TargetName = """@targetName\("([^"]+)"\)""".r
  private val LazyField = """\$lzy\d+$""".r
  private val Modifiers =
    """(?:(?:final|lazy|override|inline|transparent|sealed|abstract|case|private(?:\[\w+\])?|protected(?:\[\w+\])?)\s+)*"""
  private val ImplicitDefinition =
    ("""\bimplicit\s+""" + Modifiers + """(?:def|val|var|object|class)\s+([A-Za-z_][A-Za-z0-9_]*)""").r
  private val NamedGiven = """\bgiven\s+([A-Za-z_][A-Za-z0-9_]*)\s*(?::|\[|\()""".r

  /** The names a source's given and implicit definitions bind: an implicit def, val, object or class (an implicit
    * class's conversion method has its name) and a named given; an anonymous given compiles to a `given_...` name, read
    * by its prefix. Every one is live until proven otherwise.
    */
  def implicitNames(text: String): Set[String] =
    (ImplicitDefinition.findAllMatchIn(text) ++ NamedGiven.findAllMatchIn(text)).map(_.group(1)).toSet

  // ACC_PUBLIC, and not ACC_BRIDGE or ACC_SYNTHETIC
  private def isDeclared(name: String, flags: Int): Boolean =
    (flags & 0x0001) != 0 && (flags & 0x1040) == 0 && !name.contains('$') && !Conventional(name) &&
      !name.matches("_\\d+")

  /** Whether `text` names a class: its full name, or a dotted prefix of a name it holds (`org.example.a.Job.run`
    * names `org.example.a.Job`), a binary name's `$` read as a dot.
    */
  def mentions(text: String): String => Boolean = {
    val words = "[A-Za-z_][A-Za-z0-9_$.]*".r.findAllIn(text).map(_.replace('$', '.').stripSuffix(".")).toSet
    words.flatMap(w => w.split('.').filter(_.nonEmpty).inits.filter(_.nonEmpty).map(_.mkString(".")))
  }

  /** The string literals of a Scala source that hold a dotted name (`"org.example.scheduler.HttpCallJob"`): what a
    * reflective load names.
    */
  def stringLiterals(text: String): Seq[String] =
    """"([A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_$][A-Za-z0-9_$]*)+)"""".r.findAllMatchIn(text).map(_.group(1)).toSeq
}
