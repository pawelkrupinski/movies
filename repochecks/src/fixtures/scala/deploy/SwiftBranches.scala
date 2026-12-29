package deploy

import scala.util.matching.Regex

/** Which `#if` branch each line of a Swift source sits in, for a rule that some code compiles only under one condition
 *  (`IosLaunchEnvironmentDebugOnlySpec`: `#if DEBUG`; `IosNewSdkSymbolsSpec`: `#if compiler(>=6.4)`). */
object SwiftBranches {

  /** The lines (1-based) matching `pattern` that sit in no branch opened by `#if <condition>`: an `#else` or `#elseif`
   *  of that `#if` is outside it, and a branch nested inside it is inside. Comment lines are not read. */
  def linesOutside(source: String, condition: String, pattern: Regex): Seq[Int] = {
    // One entry per open `#if`: whether the branch being read is one of `condition`'s.
    val (_, found) = source.linesIterator.zipWithIndex.foldLeft((Nil: List[Boolean], Vector.empty[Int])) {
      case ((open, lines), (raw, index)) =>
        val line = raw.trim
        if line.startsWith("#if ") then ((line == s"#if $condition") :: open, lines)
        else if line.startsWith("#elseif") || line == "#else" then (false :: open.drop(1), lines)
        else if line.startsWith("#endif") then (open.drop(1), lines)
        else if line.startsWith("//") then (open, lines)
        else if pattern.findFirstIn(line).isDefined && !open.contains(true) then (open, lines :+ (index + 1))
        else (open, lines)
    }
    found
  }

  /** Every `.swift` file under `dir`, by name. */
  def sources(dir: java.io.File): Seq[java.io.File] =
    Option(dir.listFiles()).toSeq.flatten.sortBy(_.getName).flatMap { f =>
      if f.isDirectory then sources(f) else if f.getName.endsWith(".swift") then Seq(f) else Nil
    }
}
