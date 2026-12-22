package ratchets

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import ratchets.quality.MethodMeasures
import scala.jdk.CollectionConverters.*
import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE PUBLIC SURFACE OF THE LIBRARY'S SCALA, one line per public member, for `python3 -m ratchets.api_guard`: a consumer's own
  * specs call these objects directly, so moving or reshaping one is a break that must be announced.
  *
  * ratchets.ApiSurface --root <directory of scala sources> --out <file>
  *
  * writes `jvm <package>.<Owner>.<member>(<parameter types>): <result type>` (`_` where the source leaves the result to inference),
  * `jvm <package>.<Owner> <kind>` for each object, class, trait and enum (`<Name> type`, `<Name> given` and `<Name> case` for a type
  * member, a given and an enum case), and `<init>` for a constructor, read from the source with
  * scalameta, so no compile is needed and the lines are the same on every machine. A member marked `private` or `private[x]` is not
  * public and is left out, as is everything inside one: that is how a member is marked as internal. The first line is
  * [[SourcesHeader]].
  */
object ApiSurface {

  /** The first line of the output: `# sources <fingerprint>`, which `api_guard` recomputes from the tree, so a surface written from older
    * sources is refused rather than trusted. */
  val SourcesHeader: String = "# sources"

  def main(args: Array[String]): Unit = {
    val options = args.grouped(2).collect { case Array(flag, value) => flag -> value }.toMap
    val root = Paths.get(options.getOrElse("--root", usage()))
    val out = Paths.get(options.getOrElse("--out", usage()))
    val sources = Files.walk(root).iterator().asScala.filter(_.toString.endsWith(".scala")).toSeq.sortBy(_.toString)
    val lines = sources.flatMap(path => of(path.toString, read(path)).fold(why => sys.error(why), identity))
    val header = s"$SourcesHeader ${fingerprint(root, sources)}"
    Files.write(out, (header +: lines.sorted.distinct).map(line => s"$line\n").mkString.getBytes(StandardCharsets.UTF_8))
    println(s"api surface: ${lines.size} lines of ${sources.size} sources to $out")
  }

  /** The public lines of one source's text, or why it does not parse. */
  def of(path: String, text: String): Either[String, Seq[String]] = entries(path, text).map(_.map(_.text))

  /** The public members whose type the source leaves to inference, as `<path>:<line> <member line>`: the surface does not guard
    * their type, so a release could change it unseen; the library's own spec refuses any. */
  def inferred(path: String, text: String): Either[String, Seq[String]] =
    entries(path, text).map(_.filter(_.text.endsWith(": _")).map(entry => s"$path:${entry.stat.pos.startLine + 1} ${entry.text}"))

  /** One surface line and the statement it comes from (for its position). */
  private case class Entry(text: String, stat: Stat)

  private def entries(path: String, text: String): Either[String, Seq[Entry]] =
    MethodMeasures.parse(path, text).map(source => visit(source.stats, ""))

  private def usage(): Nothing = sys.error("ApiSurface --root <directory of scala sources> --out <file>")

  private def read(path: Path): String = new String(Files.readAllBytes(path), StandardCharsets.UTF_8)

  /** SHA-256 over each source's path from the root and bytes, in path order (`api_guard.sources_fingerprint` computes the same). */
  private def fingerprint(root: Path, sources: Seq[Path]): String = {
    val digest = MessageDigest.getInstance("SHA-256")
    sources.foreach { path =>
      digest.update(root.relativize(path).toString.getBytes(StandardCharsets.UTF_8))
      digest.update(0.toByte)
      digest.update(Files.readAllBytes(path))
      digest.update(0.toByte)
    }
    digest.digest().map(byte => f"$byte%02x").mkString
  }

  private def visit(stats: List[Stat], owner: String): Seq[Entry] = stats.flatMap(visitOne(_, owner))

  private def visitOne(stat: Stat, owner: String): Seq[Entry] = stat match {
    case p: Pkg                 => visit(p.body.stats, dotted(owner, p.ref.syntax))
    case e: Defn.ExtensionGroup => visitBody(e.body, owner)
    case other if isPublic(other) =>
      (types(other, owner) ++ callables(other, owner) ++ values(other, owner) ++ aliases(other, owner)).map(Entry(_, other)) ++
        members(other, owner)
    case _                      => Nil
  }

  private def types(stat: Stat, owner: String): Seq[String] = stat match {
    case t: Defn.Object => typeLine(owner, t.name.value, "object", "", t.templ)
    case t: Defn.Trait  => typeLine(owner, t.name.value, "trait", tparams(t.tparamClause), t.templ)
    case t: Defn.Enum   => typeLine(owner, t.name.value, "enum", tparams(t.tparamClause), t.templ) ++ constructor(dotted(owner, t.name.value), t.ctor)
    case t: Defn.Class =>
      val kind = if (t.mods.exists { case _: Mod.Case => true; case _ => false }) "case class" else "class"
      typeLine(owner, t.name.value, kind, tparams(t.tparamClause), t.templ) ++ constructor(dotted(owner, t.name.value), t.ctor)
    case _ => Nil
  }

  private def callables(stat: Stat, owner: String): Seq[String] = stat match {
    case d: Defn.Def => Seq(line(owner, d.name.value + groups(d.paramClauseGroups) + ": " + result(d.decltpe)))
    case d: Decl.Def => Seq(line(owner, d.name.value + groups(d.paramClauseGroups) + ": " + result(Some(d.decltpe))))
    case _           => Nil
  }

  private def values(stat: Stat, owner: String): Seq[String] = stat match {
    case v: Defn.Val => v.pats.map(pattern => line(owner, pattern.syntax + ": " + result(v.decltpe)))
    case v: Defn.Var => v.pats.map(pattern => line(owner, pattern.syntax + ": " + result(v.decltpe)))
    case v: Decl.Val => v.pats.map(pattern => line(owner, pattern.syntax + ": " + result(Some(v.decltpe))))
    case v: Decl.Var => v.pats.map(pattern => line(owner, pattern.syntax + ": " + result(Some(v.decltpe))))
    case _           => Nil
  }

  /** Type members, givens and enum cases. */
  private def aliases(stat: Stat, owner: String): Seq[String] = stat match {
    case t: Defn.Type             => Seq(line(owner, t.name.value + tparams(t.tparamClause) + " type = " + flat(t.body.syntax)))
    case t: Decl.Type             => Seq(line(owner, t.name.value + tparams(t.tparamClause) + " type"))
    case g: Defn.GivenAlias       => Seq(line(owner, g.name.syntax + groups(g.paramClauseGroups) + " given: " + flat(g.decltpe.syntax)))
    case g: Defn.Given            => Seq(line(owner, g.name.syntax + " given: " + g.templ.inits.map(init => flat(init.tpe.syntax)).mkString(" with ")))
    case c: Defn.EnumCase         => Seq(line(owner, c.name.value + " case")) ++ constructor(dotted(owner, c.name.value), c.ctor)
    case c: Defn.RepeatedEnumCase => c.cases.map(name => line(owner, name.value + " case"))
    case _                        => Nil
  }

  private def visitBody(body: Stat, owner: String): Seq[Entry] = body match {
    case block: Term.Block => visit(block.stats, owner)
    case single            => visitOne(single, owner)
  }

  /** The type's own line. */
  private def typeLine(owner: String, name: String, kind: String, typeParams: String, template: Template): Seq[String] = {
    val parents = template.inits.map(init => flat(init.syntax))
    val extending = if (parents.isEmpty) "" else " extends " + parents.mkString(" with ")
    Seq(s"jvm ${dotted(owner, name)}$typeParams $kind$extending")
  }

  /** A type's members (an object's under `Owner.Name`). */
  private def members(stat: Stat, owner: String): Seq[Entry] = stat match {
    case t: Defn.Object => visit(t.templ.body.stats, dotted(owner, t.name.value))
    case t: Defn.Trait  => visit(t.templ.body.stats, dotted(owner, t.name.value))
    case t: Defn.Enum   => visit(t.templ.body.stats, dotted(owner, t.name.value))
    case t: Defn.Class  => visit(t.templ.body.stats, dotted(owner, t.name.value))
    case _              => Nil
  }

  private def constructor(owner: String, ctor: Ctor.Primary): Seq[String] =
    Seq(line(owner, "<init>" + ctor.paramClauses.map(clause).mkString))

  private def groups(groups: List[Member.ParamClauseGroup]): String =
    groups.map(group => tparams(group.tparamClause) + group.paramClauses.map(clause).mkString).mkString

  private def tparams(clause: Type.ParamClause): String =
    if (clause.values.isEmpty) "" else clause.values.map(param => flat(param.syntax)).mkString("[", ", ", "]")

  /** One parameter list: names and types, a default shown as `= _` (the value is not API, having one is). */
  private def clause(clause: Term.ParamClause): String = {
    val kind = clause.mod.fold("")(mod => flat(mod.syntax) + " ")
    clause.values.map(parameter).mkString("(", ", ", ")") match {
      case list if kind.isEmpty => list
      case list                 => "(" + kind + list.drop(1)
    }
  }

  private def parameter(param: Term.Param): String = {
    val field = param.mods.collect { case mod @ (_: Mod.ValParam | _: Mod.VarParam) => flat(mod.syntax) + " " }.mkString
    val default = if (param.default.isDefined) " = _" else ""
    s"$field${param.name.value}: ${result(param.decltpe)}$default"
  }

  private def result(tpe: Option[Type]): String = tpe.fold("_")(t => flat(t.syntax))

  /** A statement marked `private` or `private[x]` is internal; one that takes no modifiers (an import, a package) is not a member. */
  private def isPublic(stat: Stat): Boolean = stat match {
    case member: Stat.WithMods => !member.mods.exists { case _: Mod.Private => true; case _ => false }
    case _                     => false
  }

  private def line(owner: String, member: String): String = s"jvm ${dotted(owner, member)}"

  private def dotted(owner: String, name: String): String = if (owner.isEmpty) name else s"$owner.$name"

  private def flat(text: String): String = text.trim.replaceAll("\\s+", " ")
}
