package tools

/** Runs of whitespace a page or feed spaces text with, as one space: what every scraper does to a title or a text node
 *  before reading it. Any whitespace or space separator, so a no-break space (`&nbsp;`) folds as a plain one. */
object Whitespace {
  private val Run = java.util.regex.Pattern.compile("""[\s\p{Z}]+""")

  extension (text: String)
    /** `text` with each whitespace run one space, trimmed. */
    def collapsedSpaces: String = Run.matcher(text).replaceAll(" ").trim
}
