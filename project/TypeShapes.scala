package kinowo.build

/**
 * THE ONE READING OF "IS THIS TYPE DATA?" over a type's text, shared by the coupling measure ([[Coupling.primitiveAliases]]:
 * a source of opaque ids counts as no data) and the quality module (`quality.Safety`: a constructor of collaborators only,
 * an opaque alias of a value). A type is a COLLABORATOR unless it is a standard value, a known data type or a container
 * of such; a function type is a collaborator, a tuple or anything else unrecognised is data (the cautious reading).
 *
 * Compiled into the build (Scala 2.12) and the quality module (Scala 3), like [[ExceptionTable]]: written in the syntax
 * both accept, and reading text, so neither needs the other's parser.
 */
object TypeShapes {

  /** Names of the standard value types: a parameter of one is data, never a collaborator. */
  val StandardValues: Set[String] = Set("String", "Int", "Long", "Double", "Float", "Short", "Byte", "Char", "Boolean", "BigDecimal",
    "BigInt", "Unit", "Duration", "FiniteDuration", "Instant", "LocalDate", "LocalTime", "LocalDateTime", "ZonedDateTime", "ZoneId",
    "Path", "URI", "URL", "Regex", "UUID", "Locale", "Any", "AnyRef", "Nothing")

  private val Containers = Set("Option", "Seq", "List", "Vector", "Set", "Map", "Array", "Iterable", "IndexedSeq", "Either", "Try")

  /** Whether the type written `text` is a collaborator, `data` being the data type names known besides [[StandardValues]]
   *  when the caller passes them in (as `quality.Safety` does; coupling passes none). */
  def isCollaborator(text: String, data: Set[String]): Boolean = {
    val t = text.takeWhile(_ != '{').trim // a refinement is judged by its base
    val members = splitTopLevel(t, Seq(" & ", " | ", " with "))
    if (members.size > 1) members.exists(isCollaborator(_, data)) // a compound is data only when every member is
    else if (t.isEmpty || t.startsWith("(") && !hasTopLevel(t, "=>")) false // a bare refinement or a tuple
    else if (hasTopLevel(t, "=>")) true
    else {
      val open = t.indexOf('[')
      if (open < 0) !data(simpleName(t))
      else {
        val base = simpleName(t.substring(0, open))
        val args = splitTopLevel(t.substring(open + 1, t.lastIndexOf(']')), Seq(","))
        if (Containers(base)) args.forall(isCollaborator(_, data)) else !data(base)
      }
    }
  }

  /** Whether `body` (the right side of an opaque alias) is data: the alias stands for the value it is. */
  def isDataAlias(body: String, data: Set[String]): Boolean = !isCollaborator(body, data ++ StandardValues)

  private def simpleName(t: String): String = t.trim.split('.').last.trim

  private def depthAt(text: String): Seq[Int] =
    text.scanLeft(0)((d, c) => if (c == '[' || c == '(') d + 1 else if (c == ']' || c == ')') d - 1 else d)

  private def hasTopLevel(text: String, token: String): Boolean =
    text.indices.exists(i => text.startsWith(token, i) && depthAt(text)(i) == 0)

  private def splitTopLevel(text: String, separators: Seq[String]): Seq[String] = {
    val depth = depthAt(text)
    val cuts = text.indices.flatMap(i => separators.find(text.startsWith(_, i)).filter(_ => depth(i) == 0).map(i -> _.length))
    val bounds = (0 -> 0) +: cuts.map { case (i, n) => i -> (i + n) }
    bounds.zip(bounds.drop(1).map(_._1) :+ text.length).map { case ((_, start), end) => text.substring(start, end) }
  }
}
