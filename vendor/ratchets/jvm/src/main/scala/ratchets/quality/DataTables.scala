package ratchets.quality

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import ratchets.config.ExceptionTable

import scala.meta.*

/**
 * THE DATA TABLES (opt-in: a consumer's `quality/baselines/quality-data-tables.tsv`; none, no table and no row): the
 * hand-written tables kept as Scala literals that the length limits do not hold. A table is a member `val` of an
 * `object` whose right-hand side is DATA, read from the code: literals (strings, interpolated strings, numbers), names and
 * selections, applications of constructors and collections (`Seq(...)`, `Map(...)`), tuples and the operators that build
 * them (`->`, `+`, `++`). A `def`, a branch (`if`, `match`, a partial function, `try`), a loop, a lambda or a block
 * anywhere in it makes it no table: logic can't hide in one. Each table must be declared (a `table<TAB><path>:<Owner.member>
 * <TAB><added><TAB><why>` row of the one exception model, ratchets.config.ExceptionTable); a declared table read as data is
 * measured by [[QualityReport]] as no method, and its lines are not its source's (`data-table` rows; one that is no data a
 * `not-data-table` row).
 */
object DataTables {

  /** The declared table file, under the repository root. */
  val DeclaredPath: String = "quality/baselines/quality-data-tables.tsv"

  /** Whether the source holds a member val by a declared key. */
  enum Presence {
    case Found, Missing
  }

  /** A declared table as read from its source: its lines, or where it stops being data (`offence`, a 1-based line;
   *  `presence` is Missing when the source holds no member val of an object by its key). */
  final case class Verdict(key: String, startLine: Int, endLine: Int, offence: Option[Int], presence: Presence = Presence.Found) {
    def isData: Boolean = presence == Presence.Found && offence.isEmpty
    def lines: Int = endLine - startLine + 1
  }

  /** The declared table keys (`<path>:<Owner.member>`) of the tsv under `root`; none when it is absent. */
  def declared(root: Path): Set[String] = {
    val file = root.resolve(DeclaredPath)
    if (!Files.isRegularFile(file)) Set.empty
    else keysOf(new String(Files.readAllBytes(file), StandardCharsets.UTF_8).linesIterator.toSeq)
  }

  // a row off its shape is the exception tables' lint's to say, not the measure's: read the rows that hold
  private def keysOf(lines: Seq[String]): Set[String] = {
    val (rows, _) = ExceptionTable.read(DeclaredPath, lines, ExceptionTable.Layout.Presence)
    rows.collect { case row if row.kind == "table" => row.key }.toSet
  }

  /** The verdict of each key of `keys` naming a member val of an object in the source at `path` (a key no member
   *  answers has none: [[QualityReport.dataTables]] says it is not found). */
  def of(path: String, text: String, keys: Set[String]): Seq[Verdict] = {
    val wanted = keys.filter(_.startsWith(s"$path:"))
    if (wanted.isEmpty) Nil
    else
      MethodMeasures.parse(path, text).toSeq.flatMap(source =>
        members(source).collect {
          case (name, v) if wanted(s"$path:$name") =>
            Verdict(s"$path:$name", v.pos.startLine + 1, v.pos.endLine + 1, offence(v.rhs))
        })
  }

  /** Every single-name member val of an object, by its dotted owner and name. */
  private def members(tree: Tree): Seq[(String, Defn.Val)] = {
    def visit(t: Tree, owners: List[String]): Seq[(String, Defn.Val)] = t match {
      case o: Defn.Object => o.templ.body.stats.flatMap {
          case v: Defn.Val => v.pats match {
              case List(p: Pat.Var) => Seq(((o.name.value :: owners).reverse.mkString(".") + "." + p.name.value) -> v)
              case _                => Nil
            }
          case other => visit(other, o.name.value :: owners)
        }
      case c: Defn.Class => c.children.flatMap(visit(_, c.name.value :: owners))
      case c: Defn.Trait => c.children.flatMap(visit(_, c.name.value :: owners))
      case other         => other.children.flatMap(visit(_, owners))
    }
    visit(tree, Nil)
  }

  /** The first line (1-based) of `rhs` that is no data; None when all of it is. */
  def offence(rhs: Tree): Option[Int] = rhs match {
    case _: Lit | _: Term.Name | _: Name | _: Type | _: Term.ArgClause | _: Type.ArgClause => children(rhs)
    case call: Term.Apply if !buildsData(call)                                                         => Some(rhs.pos.startLine + 1)
    case _: Term.Select | _: Term.Apply | _: Term.ApplyType | _: Term.Tuple | _: Term.Interpolate          => children(rhs)
    case _: Term.Assign | _: Term.Repeated                                                             => children(rhs)
    case op: Term.ApplyInfix if DataOperators(op.op.value)                                             => children(rhs)
    case _                                                                                             => Some(rhs.pos.startLine + 1)
  }

  /** A call builds data when it constructs or collects (a capitalised callee: `Seq(...)`, `Row(...)`, `Set[A](...)`), or
   *  is a lowercase method chained on data (`Row(...).mirror(NAME)`; its arguments are judged as any data) or a value
   *  factory over literals only (`Duration.ofSeconds(5)`, a prefix of [[ValueFactories]]). Any other lowercase call (`Files.readString(path)`) runs
   *  something, whatever its arguments: a table that held it would be measured as data and escape the length limits. */
  private def buildsData(call: Term.Apply): Boolean = {
    def calleeName(fun: Tree): Option[Term.Name] = fun match {
      case name: Term.Name       => Some(name)
      case select: Term.Select   => Some(select.name)
      case applied: Term.ApplyType => calleeName(applied.fun)
      case _                     => None
    }
    def literal(t: Tree): Boolean = t match {
      case _: Lit                  => true
      case op: Term.ApplyInfix     => DataOperators(op.op.value) && literal(op.lhs) && op.argClause.values.forall(literal)
      case Term.ApplyUnary(_, arg) => literal(arg)
      case _                       => false
    }
    def chainedOnData(fun: Tree): Boolean = fun match {
      case select: Term.Select => select.qual match {
          case _: Term.Apply | _: Lit | _: Term.Interpolate => true
          case inner: Term.Select                            => chainedOnData(inner)
          case _                                             => false
        }
      case _ => false
    }
    calleeName(call.fun) match {
      case Some(name) if name.value.headOption.exists(_.isUpper) => true
      case Some(name) =>
        chainedOnData(call.fun) || (ValueFactories.exists(name.value.startsWith) && call.argClause.values.forall(literal))
      case None => false
    }
  }

  /** The name prefixes of the methods that make a value of literals (`Duration.ofSeconds`, `Locale.forLanguageTag`). */
  private val ValueFactories = Seq("of", "from", "parse", "valueOf", "forLanguageTag")

  /** The operators that build data: a pair, a concatenation of strings or collections. */
  private val DataOperators = Set("->", "+", "++", ":+", "+:")

  private def children(t: Tree): Option[Int] = t.children.iterator.map(offence).collectFirst { case Some(line) => line }
}
