package tools

/** The `CanEqual` of the library types this code compares -- the JDK's and Scala's own that carry none: a Java class has
 *  no companion to hold one, so under `-language:strictEquality` (build.sbt's `strictEquality`) a `==` between two of
 *  them compiles only with a given in scope, `import tools.LibraryEquality.given`. Each is reflexive: a type compared
 *  with itself, never with another. */
object LibraryEquality {
  given CanEqual[Character.UnicodeScript, Character.UnicodeScript] = CanEqual.derived
  given CanEqual[Class[?], Class[?]] = CanEqual.derived
  given CanEqual[java.nio.file.Path, java.nio.file.Path] = CanEqual.derived
  given CanEqual[Thread, Thread] = CanEqual.derived
  given CanEqual[ThreadGroup, ThreadGroup] = CanEqual.derived
  given CanEqual[java.time.Instant, java.time.Instant] = CanEqual.derived
  given CanEqual[java.time.LocalDate, java.time.LocalDate] = CanEqual.derived
  given CanEqual[java.time.LocalDateTime, java.time.LocalDateTime] = CanEqual.derived
  given CanEqual[java.time.LocalTime, java.time.LocalTime] = CanEqual.derived
  given CanEqual[java.time.ZoneId, java.time.ZoneId] = CanEqual.derived
  given CanEqual[java.time.Duration, java.time.Duration] = CanEqual.derived
  given CanEqual[java.time.DayOfWeek, java.time.DayOfWeek] = CanEqual.derived
  given CanEqual[java.time.Month, java.time.Month] = CanEqual.derived
  given CanEqual[Character.UnicodeBlock, Character.UnicodeBlock] = CanEqual.derived

  /** Universal equality, for the one kind of code whose comparison IS the universal one: a reflective walk over
   *  values of any type (a deep diff of decoded records). Imported inside that method only
   *  (`import tools.LibraryEquality.ReflectiveWalkOnly.given`): anywhere else it switches the strict check off. */
  object ReflectiveWalkOnly {
    given CanEqual[Any, Any] = CanEqual.derived
  }
}
