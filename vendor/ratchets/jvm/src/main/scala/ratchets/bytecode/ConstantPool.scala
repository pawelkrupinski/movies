package ratchets.bytecode

import java.io.DataInputStream

/** THE CONSTANT POOL OF ONE CLASS FILE, as the parallel arrays the format gives it: each entry's tag, its first and second
  * operand (an index into the pool, or an int) and its text for a UTF-8 entry. The reads every class-file reader makes of
  * an entry (a class's dotted name, a member's name and descriptor) live here, so the readers hold no copy of them.
  */
private[bytecode] final class ConstantPool(
    val tags: Array[Int],
    val first: Array[Int],
    val second: Array[Int],
    val utf8: Array[String]) {

  def size: Int = tags.length

  /** The text of a UTF-8 entry; none for a slot that holds no such entry. */
  def textOf(index: Int): Option[String] = Option(utf8(index))

  /** A class entry's name, dotted (`services.Foo$Bar`); an array's is its descriptor. */
  def className(index: Int): String = utf8(first(index)).replace('/', '.')

  /** A field or method reference's own name. */
  def memberName(index: Int): String = utf8(first(second(index)))

  /** A field or method reference's descriptor. */
  def memberDescriptor(index: Int): String = utf8(second(second(index)))

  /** What a constant reads as an operand (a string, an int or a class; "?" for any other). */
  def operandText(index: Int): String = tags(index) match {
    case 8 => "\"" + ClassReferences.Operands.clean(utf8(first(index)))
    case 3 => "#" + first(index)
    case 7 => "class " + className(index)
    case _ => "?"
  }

  /** An invoke's callee (`owner#name`) and descriptor; an invokedynamic names no class: its call site is `dynamic#<name>`. */
  def invoked(index: Int): (String, String) =
    (
      (if (tags(index) == 18) "dynamic" else className(first(index))) + "#" + memberName(index),
      memberDescriptor(index))

  /** A field reference as `owner.name`. */
  def fieldNamed(index: Int): String = className(first(index)) + "." + memberName(index)

  /** The entry at `index`, read from `in`; how many slots it takes (a long or a double takes two). */
  private[bytecode] def readEntry(in: DataInputStream, index: Int): Int = {
    val tag: Int = in.readUnsignedByte()
    tags(index) = tag
    tag match {
      case 1                          => utf8(index) = in.readUTF(); 1
      case 7 | 8 | 16 | 19 | 20       => first(index) = in.readUnsignedShort(); 1
      case 3 | 4                      => first(index) = in.readInt(); 1
      case 5 | 6                      => in.readLong(); 2
      case 9 | 10 | 11 | 12 | 17 | 18 => first(index) = in.readUnsignedShort(); second(index) = in.readUnsignedShort(); 1
      case 15                         => in.readUnsignedByte(); first(index) = in.readUnsignedShort(); 1
      case other                      => throw new IllegalArgumentException(s"constant pool tag $other")
    }
  }
}

private[bytecode] object ConstantPool {

  /** The pool read from `in`, which stands just past the class file's version. */
  def read(in: DataInputStream): ConstantPool = {
    val count: Int = in.readUnsignedShort()
    val pool = new ConstantPool(new Array[Int](count), new Array[Int](count), new Array[Int](count), new Array[String](count))
    var index = 1
    while (index < count) index += pool.readEntry(in, index)
    pool
  }
}
