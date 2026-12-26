package ratchets.bytecode

import ratchets.config.SourceText

/** WRITTEN CODE, TOLD FROM A MACRO'S (project/DataCoupling.scala reads it): a class file holds the bytecode of Circe's
  * `deriveCodec`, Tapir's `Schema.derived`, PureConfig's readers and Quill's `quote` / `run` beside the class's own,
  * and no flag tells them apart: an endpoints object of five `val`s compiles to 140 methods taking 500 branches. But a
  * macro's expansion sits on the source line of the call that expands it (the LineNumberTable), so the SOURCE says how
  * much of a line's bytecode somebody wrote:
  *
  *   - a line's branches are written only as far as the line writes decisions: at most one for each `if`, `case`,
  *     `match`, `while`, `catch`, `&&` and `||` on it (a `case class` is none);
  *   - a method is written only when the source defines its name (`def`): a codec's `$anonfun`, a `given`'s accessor, a
  *     case class's `copy` and an enum's `valueOf` are in no source.
  *
  * So `implicit val codec: Codec[RoleView] = deriveCodec` writes no decision however many branches it compiles to, and
  * no list of macro names has to be kept.
  */
object WrittenCode {

  /** What a type's own source gives it to do: `methods`, the methods it writes that decide something, and `decisions`,
    * the decisions they and the lambdas in them take. A method deciding nothing is no logic however long it is: an
    * error's message, a query's `copy` with one filter set.
    */
  final case class Logic(methods: Int, decisions: Int) derives CanEqual

  private val Decision = """\b(?:if|while|match|catch)\b|\bcase\b(?!\s+(?:class|object)\b)|&&|\|\|""".r
  private val Defined = """\bdef\s+([A-Za-z_$][\w$]*|[^\s\w\[(:=]+)""".r
  private val ValueClass = """\bclass\s+(\w+)[^{}=]*?\)\s*extends\s+AnyVal\b""".r
  private val OpaqueAlias = """\bopaque\s+type\s+(\w+)""".r
  private val Named = """[A-Za-z_$][\w$]*""".r

  /** The language a source is written in: Java writes every method it compiles to. */
  enum Language derives CanEqual {
    case Scala, Java
  }

  object Language {
    def of(file: String): Language = if (file.endsWith(".java")) Java else Scala
  }

  /** One source, its comments, strings and character literals blanked: each line's decisions, the methods it defines
    * and the names it writes.
    */
  final class Source(text: String, language: Language = Language.Scala) {
    private val code: String = blanked(text)
    private val lines: Vector[String] = code.split("\n", -1).toVector

    private val defined: Set[String] =
      Defined.findAllMatchIn(code).map(m => scala.reflect.NameTransformer.encode(m.group(1))).toSet

    /** Whether the source writes a method of that name, as a class file spells it (`+` as `$plus`). Java has no macro:
      * it writes every method it compiles to.
      */
    def defines(method: String): Boolean = language == Language.Java || defined(method)

    /** Every name the source writes, an import's included. */
    val names: Set[String] = Named.findAllIn(code).toSet

    /** The types the source defines as a wrapper of one value: a value class, an opaque alias. */
    val values: Set[String] =
      (ValueClass.findAllMatchIn(code) ++ OpaqueAlias.findAllMatchIn(code)).map(_.group(1)).toSet

    val hasOpaqueAlias: Boolean = OpaqueAlias.findFirstIn(code).nonEmpty

    def decisionsOn(line: Int): Int = lines.lift(line - 1).fold(0)(l => Decision.findAllMatchIn(l).size)
  }

  /** The logic the source wrote into the class files of ONE named type. A line two methods share (a lambda's and its
    * enclosing method's) is counted once.
    */
  def logic(source: Source, classes: Seq[ClassReferences.Compiled]): Logic = {
    val methods = classes.flatMap(_.shape.methods).filterNot(m => Initialisers(m.name))
    val decisions = methods
      .flatMap(_.branches)
      .groupBy(_.line)
      .map { case (line, on) => math.min(on.map(_.branches).sum, source.decisionsOn(line)) }
      .sum
    Logic(methods.count(m => source.defines(definedName(m.name)) && decides(source, m)), decisions)
  }

  /** Which of the source's top-level types `tops` only wrap a value: the value classes and opaque aliases it writes,
    * and the `X$package` a top-level opaque alias compiles into, its companion inside it, when the file puts nothing
    * else there. A top-level `def` or `val` beside the alias leaves the holder counted.
    */
  def wrappedValues(source: Source, tops: Set[String], classes: Seq[ClassReferences.Compiled]): Set[String] = {
    def holdsOnlyAliases(holder: String): Boolean =
      source.hasOpaqueAlias && classes
        .filter(c => c.name == holder || c.name == holder + "$")
        .flatMap(_.shape.methods)
        .forall(m => Initialisers(m.name) || m.name == "writeReplace")
    tops.filter { top =>
      source.values(top.substring(top.lastIndexOf('.') + 1)) || (top.endsWith("$package") && holdsOnlyAliases(top))
    }
  }

  /** A class's, an object's and a trait's initialisation: the values its vals hold are data, not logic. */
  private val Initialisers: Set[String] = Set("<init>", "<clinit>", "$init$")

  /** The source's name of a compiled method: a `def` inside another compiles to `name$1`. */
  private def definedName(method: String): String = method.replaceFirst("""\$\d+$""", "")

  private def decides(source: Source, m: ClassReferences.Method): Boolean =
    m.branches.exists(on => source.decisionsOn(on.line) > 0)

  /** `text` with every comment, string and character literal blanked, its lines kept. */
  def blanked(text: String): String = {
    val out = new StringBuilder(text.length)
    var i = 0
    while (i < text.length) {
      val blank = blankedEnd(text, i).map(math.min(_, text.length))
      val to = blank.getOrElse(i + 1)
      out ++= (if (blank.isEmpty) text.substring(i, to) else text.substring(i, to).map(c => if (c == '\n') '\n' else ' '))
      i = to
    }
    out.toString
  }

  /** Where the comment or literal starting at `at` ends (past the end of the text when it is not closed); none when
    * `at` starts none.
    */
  private def blankedEnd(text: String, at: Int): Option[Int] =
    if (text.startsWith("//", at)) Some(lineEnd(text, at))
    else if (text.startsWith("/*", at)) Some(SourceText.blockCommentEnd(text, at))
    else if (text.startsWith("\"\"\"", at)) Some(tripleQuotedEnd(text, at))
    else if (text.charAt(at) == '"') Some(stringEnd(text, at))
    else characterEnd(text, at)

  private def lineEnd(text: String, at: Int): Int = { val end = text.indexOf('\n', at); if (end < 0) text.length else end }

  private def after(text: String, stop: String, from: Int): Int = {
    val at = text.indexOf(stop, from); if (at < 0) text.length else at + stop.length
  }

  /** A triple-quoted string's end, and any quotes right after it (`""""` closes on the last three). */
  private def tripleQuotedEnd(text: String, at: Int): Int = {
    var end = after(text, "\"\"\"", at + 3)
    while (end < text.length && text.charAt(end) == '"') end += 1
    end
  }

  private def stringEnd(text: String, at: Int): Int = {
    var end = at + 1
    while (end < text.length && text.charAt(end) != '"' && text.charAt(end) != '\n')
      end += (if (text.charAt(end) == '\\') 2 else 1)
    end + 1
  }

  /** A character literal's end: an escaped one (`'\n'`) to its closing quote, a plain one three characters. */
  private def characterEnd(text: String, at: Int): Option[Int] =
    if (text.charAt(at) != '\'') None
    else if (text.startsWith("\\", at + 1)) Some(after(text, "'", at + 3))
    else Option.when(at + 2 < text.length && text.charAt(at + 2) == '\'')(at + 3)
}
