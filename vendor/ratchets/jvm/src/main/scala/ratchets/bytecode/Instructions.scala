package ratchets.bytecode

import scala.collection.immutable.BitSet

/** THE INSTRUCTIONS OF ONE METHOD BODY: each opcode's length and what it names, read from the code array. Every
  * constant-pool index the instructions name goes to `constant` (each instruction's offset to `offset` first); a field
  * write's to `written` too; the offset of each branch (a conditional jump, a switch) to `branch`.
  */
private[bytecode] object Instructions {

  /** Opcodes naming a constant by a one-byte index (`ldc`). */
  private val ByteIndexed: BitSet = BitSet(0x12)

  /** Opcodes naming a constant by a two-byte index: the field and method instructions, `new`, the array and type ones, an
    * invokedynamic and `multianewarray` (whose length differs, see [[Lengths]]).
    */
  private val ShortIndexed: BitSet =
    BitSet(0x13, 0x14, 0xb2, 0xb3, 0xb4, 0xb5, 0xb6, 0xb7, 0xb8, 0xb9, 0xba, 0xbb, 0xbd, 0xc0, 0xc1, 0xc5)

  /** `putstatic` and `putfield`. */
  private val FieldWrites: BitSet = BitSet(0xb3, 0xb5)

  /** The conditional jumps (`ifeq` to `if_acmpne`, `ifnull`, `ifnonnull`) and the two switches. */
  private val Branching: BitSet = BitSet.fromSpecific(0x99 to 0xa6) ++ BitSet(0xc6, 0xc7, 0xaa, 0xab)

  /** The length of each opcode (1 where nothing else is said; 0 for `wide` and the two switches, whose length depends on
    * the code: [[variableLength]]).
    */
  private val Lengths: Array[Int] = {
    val lengths = Array.fill(256)(1)
    def set(length: Int, opcodes: Iterable[Int]): Unit = opcodes.foreach(lengths(_) = length)
    set(2, Seq(0x12, 0x10, 0x15, 0x16, 0x17, 0x18, 0x19, 0x36, 0x37, 0x38, 0x39, 0x3a, 0xa9, 0xbc))
    set(3, (0x99 to 0xa8) ++ Seq(0x13, 0x14, 0xb2, 0xb3, 0xb4, 0xb5, 0xb6, 0xb7, 0xb8, 0xbb, 0xbd, 0xc0, 0xc1, 0xc6, 0xc7, 0x11, 0x84))
    set(4, Seq(0xc5))
    set(5, Seq(0xb9, 0xba, 0xc8, 0xc9))
    set(0, Seq(0xc4, 0xaa, 0xab))
    lengths
  }

  def walk(code: Array[Byte], offset: Int => Unit, constant: Int => Unit, written: Int => Unit, branch: Int => Unit): Unit = {
    var pc = 0
    while (pc < code.length) {
      offset(pc)
      val op: Int = u1(code, pc)
      report(code, pc, op, constant, written, branch)
      pc += (if (Lengths(op) > 0) Lengths(op) else variableLength(code, pc, op))
    }
  }

  /** What the instruction `op` at `pc` names: its constant, its field write, its branch. */
  private def report(code: Array[Byte], pc: Int, op: Int, constant: Int => Unit, written: Int => Unit, branch: Int => Unit): Unit = {
    if (ByteIndexed(op)) constant(u1(code, pc + 1))
    if (ShortIndexed(op)) constant(u2(code, pc + 1))
    if (FieldWrites(op)) written(u2(code, pc + 1))
    if (Branching(op)) branch(pc)
  }

  /** The jumps by a two-byte offset: the conditional ones, `goto` and `jsr`. */
  private val ShortJumps: BitSet = BitSet.fromSpecific(0x99 to 0xa8) ++ BitSet(0xc6, 0xc7)

  /** `goto_w` and `jsr_w`, by a four-byte offset. */
  private val WideJumps: BitSet = BitSet(0xc8, 0xc9)

  /** The instructions after which control never falls to the next: the `goto`s, the returns, `athrow`, `ret`. */
  private val EndsFlow: BitSet = BitSet.fromSpecific(0xac to 0xb1) ++ BitSet(0xa7, 0xc8, 0xbf, 0xa9)

  /** Where control may go after the instruction at `pc`: its jump's or switch's targets, and the next instruction unless
    * it ends the flow (a `goto`, a return, `athrow`, `ret`). A `jsr` goes to its subroutine and, as the subroutine's
    * `ret` returns, on to the next. Thrown exceptions are the exception table's ([[ControlFlow]]).
    */
  def successors(code: Array[Byte], pc: Int): Seq[Int] = {
    val op: Int = u1(code, pc)
    val next = pc + (if (Lengths(op) > 0) Lengths(op) else variableLength(code, pc, op))
    targets(code, pc, op) ++ (if (next < code.length && !EndsFlow(op)) Seq(next) else Nil)
  }

  /** A jump's target or a switch's targets and default (none for any other instruction). */
  private def targets(code: Array[Byte], pc: Int, op: Int): Seq[Int] =
    if (ShortJumps(op)) Seq(pc + s2(code, pc + 1))
    else if (WideJumps(op)) Seq(pc + s4(code, pc + 1))
    else if (op == 0xaa || op == 0xab) switchTargets(code, pc, op)
    else Nil

  /** A table switch's (`0xaa`: low, high, an offset each) or a lookup switch's (pairs of key and offset) targets and default. */
  private def switchTargets(code: Array[Byte], pc: Int, op: Int): Seq[Int] = {
    val at = pc + 1 + (3 - (pc % 4))
    val offsets =
      if (op == 0xaa) (0 to s4(code, at + 8) - s4(code, at + 4)).map(i => s4(code, at + 12 + 4 * i))
      else (0 until s4(code, at + 4)).map(i => s4(code, at + 12 + 8 * i))
    (s4(code, at) +: offsets).map(pc + _)
  }

  private def s2(code: Array[Byte], at: Int): Int = ((code(at) << 8) | u1(code, at + 1)).toShort.toInt

  private def u1(code: Array[Byte], at: Int): Int = code(at) & 0xff
  private def u2(code: Array[Byte], at: Int): Int = (u1(code, at) << 8) | u1(code, at + 1)
  private def s4(code: Array[Byte], at: Int): Int = (u2(code, at) << 16) | u2(code, at + 2)

  /** The length of `wide`, a table switch or a lookup switch (padded to a multiple of 4). */
  private def variableLength(code: Array[Byte], pc: Int, op: Int): Int = {
    val at: Int = pc + 1 + (3 - (pc % 4))
    op match {
      case 0xc4 => if (u1(code, pc + 1) == 0x84) 6 else 4
      case 0xaa => 12 + (s4(code, at + 8) - s4(code, at + 4) + 1) * 4 + (at - pc)
      case _    => 8 + s4(code, at + 4) * 8 + (at - pc)  // 0xab: only these three opcodes have no fixed length (Lengths)
    }
  }
}
