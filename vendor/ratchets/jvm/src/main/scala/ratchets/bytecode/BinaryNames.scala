package ratchets.bytecode

/** What the bytecode measures share in naming a class or a method read from a class file. */
object BinaryNames {

  /** The methods that initialise: a constructor, a static initialiser, a trait's `$init$`. */
  val Initialisers: Set[String] = Set("<init>", "<clinit>", "$init$")

  /** A dotted name's last segment. */
  def simple(name: String): String = name.substring(name.lastIndexOf('.') + 1)
}
