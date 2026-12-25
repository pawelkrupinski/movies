package tools

/** `tools.LibraryEquality`'s twin for the libraries `base` does not see -- Play's and the Mongo driver's types this code
 *  compares, which carry no `CanEqual`: `import tools.DriverEquality.given`. Each is reflexive. */
object DriverEquality {
  given CanEqual[play.api.Mode, play.api.Mode] = CanEqual.derived
  given CanEqual[com.mongodb.ErrorCategory, com.mongodb.ErrorCategory] = CanEqual.derived
}
