package ratchets.bytecode

/** THE BACKWARD PARSE OF ONE METHOD BODY'S OPERAND STACK (see [[ClassReferences.Operands]] for what it reads): `starts` are
  * the instruction offsets of `code`; `constant`, `invoked`, `field` and `local` read the constant pool and the local
  * variable table.
  */
private[bytecode] final class OperandReader(code: Array[Byte], starts: IndexedSeq[Int], sources: OperandReader.Sources) {
  import OperandReader.*
  import sources.{constant, field, invoked, local}

  private def u1(at: Int): Int = code(at) & 0xff
  private def u2(at: Int): Int = (u1(at) << 8) | u1(at + 1)

  /** Each invoke's offset -> its operands' text. */
  def invokes: Map[Int, String] =
    starts.indices
      .filter(i => u1(starts(i)) >= 0xb6 && u1(starts(i)) <= 0xb9)
      .map(i => starts(i) -> operandsOf(i))
      .filter(_._2.nonEmpty)
      .toMap

  /** The text of the operands of the invoke at instruction `i`: empty when every one is unresolved. */
  private def operandsOf(i: Int): String = {
    var before = i - 1
    val operands = (0 until operandCount(starts(i))).map { _ =>
      if (before < 0) "?"
      else {
        val (text, next) = operand(before)
        before = next
        text
      }
    }.reverse
    if (operands.forall(_ == "?")) "" else operands.mkString(",")
  }

  private def operandCount(at: Int): Int = {
    val (_, descriptor) = invoked(u2(at + 1))
    argumentCount(descriptor) + (if (u1(at) == 0xb8 || u1(at) == 0xba) 0 else 1)
  }

  /** The instruction before `count` operands, the last ending at instruction `from` (-1 once one is not resolved). */
  private def skipOperands(from: Int, count: Int): Int =
    (0 until count).foldLeft(from)((before, _) => if (before >= 0) operand(before)._2 else before)

  /** The operand ending at instruction `i`: its text and the instruction before it (-1 when it is not resolved). */
  private def operand(i: Int): (String, Int) =
    if (i < 0) Unknown
    else {
      val at = starts(i)
      val op = u1(at)
      op match {
        case _ if Leaves(op) => leaf(i, at, op)
        case 0xb4            => fieldOfOperand(i, at)
        case 0xc0            => operand(i - 1)
        // a producer taking one operand and giving one back: an array of that size, a length, a type test --
        // unresolved, its operand skipped
        case 0xbc | 0xbd | 0xbe | 0xc1       => ("?", operand(i - 1)._2)
        case 0x53                            => storedArray(i)
        case 0xb6 | 0xb7 | 0xb8 | 0xb9 | 0xba => callResult(i, at, op)
        case _                               => Unknown
      }
    }

  /** A producer that takes no operand: a local, `null`, an int, a string or class constant, a static field. */
  private def leaf(i: Int, at: Int, op: Int): (String, Int) = op match {
    case 0xb2                            => (s"S:${field(u2(at + 1))}", i - 1)
    case 0x19                            => (local(u1(at + 1), at).fold("?")("L:" + _), i - 1)
    case _ if op >= 0x2a && op <= 0x2d => (local(op - 0x2a, at).fold("?")("L:" + _), i - 1)
    case _                               => (constantOperand(at, op), i - 1)
  }

  private def constantOperand(at: Int, op: Int): String = op match {
    case 0x01                           => "null"
    case _ if op >= 0x02 && op <= 0x08 => s"#${op - 3}"
    case 0x10                           => s"#${code(at + 1)}"
    case 0x12                           => constant(u1(at + 1))
    case _                              => constant(u2(at + 1))
  }

  /** A field of an operand (`L:this.name`). */
  private def fieldOfOperand(i: Int, at: Int): (String, Int) = {
    val (receiver, before) = operand(i - 1)
    val named: String = field(u2(at + 1))
    (if (receiver == "?") "?" else s"$receiver.${named.substring(named.lastIndexOf('.') + 1)}", before)
  }

  /** A call's result: a constructed or applied object, else unresolved (a string concatenation's too) with its own operands skipped. */
  private def callResult(i: Int, at: Int, op: Int): (String, Int) =
    if (op == 0xb7 && invoked(u2(at + 1))._1.endsWith("#<init>")) constructed(i)
    else if (op == 0xb6 && invoked(u2(at + 1))._1.endsWith("$#apply")) applied(i)
    else ("?", skipOperands(i - 1, operandCount(at)))

  // the object a constructor call at instruction `i` made (`new C; dup; arguments; invokespecial C.<init>`): `N:C`,
  // its arguments skipped. Two objects of different classes are never the same value.
  private def constructed(i: Int): (String, Int) = {
    val before = skipOperands(i - 1, operandCount(starts(i)) - 1)
    if (before >= 1 && u1(starts(before)) == 0x59 && u1(starts(before - 1)) == 0xbb)
      ("N:" + invoked(u2(starts(i) + 1))._1.stripSuffix("#<init>"), before - 2)
    else Unknown
  }

  // the object a companion's `apply` at instruction `i` made (`C$.MODULE$; arguments; invokevirtual C$.apply`): `N:C`,
  // as for a constructor
  private def applied(i: Int): (String, Int) = {
    val before = skipOperands(i - 1, operandCount(starts(i)) - 1)
    if (before >= 0 && u1(starts(before)) == 0xb2)
      ("N:" + invoked(u2(starts(i) + 1))._1.stripSuffix("$#apply"), before - 1)
    // a companion reached through a call (`Predef.Map.apply(..)`) is no made object: a call's result, its receiver skipped
    else if (before >= 0) ("?", operand(before)._2)
    else Unknown
  }

  // an array built in place, as a varargs call's (`new T[n]; dup; 0; a; aastore; dup; 1; b; aastore`): its elements are
  // skipped one by one, back to the `anewarray` -- unresolved, but the operands before it stay resolved. `i` is the
  // last `aastore`: its value, its index, the `dup` of the array, then the array so far.
  private def storedArray(i: Int): (String, Int) = {
    val afterIndex = operand(operand(i - 1)._2)._2
    if (afterIndex >= 1 && u1(starts(afterIndex)) == 0x59) ("?", operand(afterIndex - 1)._2) else Unknown
  }
}

private[bytecode] object OperandReader {

  /** What the reader asks of the class file: a constant's text, an invoke's callee and descriptor, a field's `owner.name`,
    * and the local variable in a slot at an offset.
    */
  final case class Sources(
      constant: Int => String,
      invoked: Int => (String, String),
      field: Int => String,
      local: (Int, Int) => Option[String])

  private val Unknown: (String, Int) = ("?", -1)

  /** The opcodes of the producers that take no operand: `aload_0..3`, `aload`, `aconst_null`, `iconst_m1..5`, `bipush`,
    * `ldc`, `ldc_w`, `ldc2_w` and `getstatic`.
    */
  private val Leaves: Set[Int] = Set(0x19, 0x01, 0x10, 0x12, 0x13, 0xb2) ++ (0x2a to 0x2d) ++ (0x02 to 0x08)

  /** How many arguments a method descriptor takes. */
  private def argumentCount(descriptor: String): Int = {
    var i = 1
    var n = 0
    while (descriptor.charAt(i) != ')') {
      while (descriptor.charAt(i) == '[') i += 1
      if (descriptor.charAt(i) == 'L') i = descriptor.indexOf(';', i)
      i += 1; n += 1
    }
    n
  }
}
