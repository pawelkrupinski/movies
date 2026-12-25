package ratchets.bytecode

import java.io.{ByteArrayInputStream, DataInputStream}
import scala.collection.mutable.{ArrayBuffer, Map as MutableMap, Set as MutableSet}
import ratchets.bytecode.ClassReferences.{Compiled, Field, LineBranches, Method, Shape}

/** THE READ OF ONE CLASS FILE (what [[ClassReferences.read]] returns): the class's header, fields and methods in file
  * order, each method's Code attribute walked for the classes, calls, branches and lambdas its instructions name, and the
  * lambdas named once the class's BootstrapMethods attribute (after the methods) is read. A reader is used once: it holds
  * the stream position and what the method being read has gathered so far.
  */
private[bytecode] final class ClassFileReader private (in: DataInputStream, pool: ConstantPool) {
  import ClassFileReader.*

  private val uses = Set.newBuilder[String]
  private val calls = Set.newBuilder[String]
  // the calls and objects a method other than a constructor or static initialiser makes
  private val bodyCalls = Set.newBuilder[String]
  private val bodyModules = Set.newBuilder[String]
  private val lambdas = Set.newBuilder[String]
  private val modules = Set.newBuilder[String]
  private val rewritten = Set.newBuilder[(String, String)]
  // each bootstrap method's lambda body, by bootstrap index
  private val bootstrapBodies = MutableMap.empty[Int, String]
  private var inInitialiser = false
  private var inConstructor = false
  private var muted = false
  // the method being read's uses and calls: one pair of sets, emptied as each method starts (the order a small set
  // iterates in follows the table it was filled in)
  private val methodUses = MutableSet.empty[String]
  private val methodCalls = MutableSet.empty[String]
  private var method = new MethodState(methodUses, methodCalls)

  /** What the method being read has gathered (emptied as each method starts, kept as it ends). */
  private final class MethodState(val uses: MutableSet[String], val calls: MutableSet[String]) {
    val branches = ArrayBuffer.empty[LineBranches]
    // each call's offset, and the line table's (offset, line) entries
    val callOffsets = ArrayBuffer.empty[(String, Int)]
    val lineStarts = ArrayBuffer.empty[(Int, Int)]
    var operandsAt: Map[Int, String] = Map.empty
    // the invokedynamics (bootstrap index, call site descriptor, offset), the calls with their offset and descriptor in
    // order (what takes a lambda it builds), and the field writes' offsets (what keeps a lambda built just before)
    val indys = ArrayBuffer.empty[(Int, String, Int)]
    val callDescriptors = ArrayBuffer.empty[(String, Int, String)]
    val puts = ArrayBuffer.empty[Int]
    // the body being read: each instruction's offset, where each branch is, and the LocalVariableTable's
    // (slot, first offset, offset past the last, name)
    val starts = ArrayBuffer.empty[Int]
    val branchesAt = ArrayBuffer.empty[Int]
    val localNames = ArrayBuffer.empty[(Int, Int, Int, String)]
    // the lines of its calls and lambdas built no run executes together (ControlFlow)
    var exclusive: Map[Int, Set[Int]] = Map.empty
    // the offset of the instruction being read
    var pc = 0
  }

  private def classFile(): Compiled = {
    val access: Int = in.readUnsignedShort()
    val self: Int = in.readUnsignedShort()
    val superIndex: Int = in.readUnsignedShort()
    classEntry(superIndex)
    val interfaces = readInterfaces()
    val fields = readFields()
    val read = readMethods()
    attributes(code = false)
    val name: String = pool.className(self)
    val shape = Shape(
      if (superIndex > 0) pool.className(superIndex) else "",
      interfaces,
      (access & 0x0200) != 0,
      (access & 0x0400) != 0,
      fields,
      calls.result(),
      modules.result() - name,
      rewritten.result().collect { case (owner, field) if owner == name => field },
      calls.result() -- bodyCalls.result(),
      modules.result() -- bodyModules.result() - name,
      lambdas.result(),
      read.map(withLambdas)
    )
    Compiled(name, uses.result().map(_.replace('/', '.')) - name, shape)
  }

  private def readInterfaces(): Seq[String] = (0 until in.readUnsignedShort()).map { _ =>
    val index: Int = in.readUnsignedShort(); classEntry(index); pool.className(index)
  }

  private def readFields(): Seq[Field] = (0 until in.readUnsignedShort()).map { _ =>
    val flags: Int = in.readUnsignedShort()
    val fieldName: String = pool.utf8(in.readUnsignedShort())
    val descriptor: Int = in.readUnsignedShort()
    signature(descriptor)
    val generic = fieldSignature()
    // the field's type: its descriptor, and its generic signature
    val types: Seq[String] = (typesOf(pool.utf8(descriptor)) ++ generic).map(_.replace('/', '.')).distinct
    Field(fieldName, (flags & 0x0008) != 0, (flags & 0x0010) != 0, types)
  }

  /** The classes a field's Signature attribute names (none without one); its other attributes are skipped. */
  private def fieldSignature(): Seq[String] = {
    var generic: Seq[String] = Nil
    (0 until in.readUnsignedShort()).foreach { _ =>
      val attribute: String = pool.utf8(in.readUnsignedShort())
      val length: Int = in.readInt()
      if (attribute == "Signature") {
        val index: Int = in.readUnsignedShort(); signature(index); generic = typesOf(pool.utf8(index))
      } else skip(length)
    }
    generic
  }

  /** Each method as read, with the invokedynamics, calls and field writes its lambdas are named from (once the class's
    * BootstrapMethods attribute, after the methods, is read: [[withLambdas]]).
    */
  private def readMethods(): Seq[(Method, MethodState)] = (0 until in.readUnsignedShort()).map { _ =>
    val flags: Int = in.readUnsignedShort()
    val name: String = pool.utf8(in.readUnsignedShort())
    // a constructor, a static initialiser, or a trait val's setter (Scala 3's `<trait>$_setter_$<val>_$eq`, which the
    // trait's `$init$` calls once from the implementing class's constructor): initialisation, no rewrite
    inInitialiser = name == "<init>" || name == "<clinit>" || name == "$init$" // `$init$`: a trait's vals, initialised
    inConstructor = inInitialiser || name.contains("$_setter_$")
    val descriptor: Int = in.readUnsignedShort()
    methodUses.clear(); methodCalls.clear()
    method = new MethodState(methodUses, methodCalls)
    // the mirror's signature and body are the compiler's, not the source's: read past them
    muted = isMirrorOrdinal(name, pool.utf8(descriptor))
    signature(descriptor); attributes(code = false)
    muted = false
    val state = method
    val read = Method(
      name,
      pool.utf8(descriptor),
      (flags & 0x0002) != 0,
      state.uses.toSet.map(_.replace('/', '.')),
      state.calls.toSet,
      flags,
      state.branches.toList,
      lineOf(state.callOffsets.toSeq, state.lineStarts.toSeq),
      operands = operandsOf(state.callOffsets.toSeq, state.lineStarts.toSeq, state.operandsAt),
      siteDescriptors = descriptorsOf(state.callDescriptors.toSeq, state.lineStarts.toSeq),
      exclusive = state.exclusive
    )
    (read, state)
  }

  /** A method with the lambdas it builds: as tasks, as thunks, where each is handed, which it stores, and its type. */
  private def withLambdas(read: (Method, MethodState)): Method = {
    val (m, state) = read
    val indys = state.indys.toSeq
    m.copy(
      thunks = bodiesOf(indys, "scala/Function0"),
      tasks = bodiesOf(indys, "java/lang/Runnable", "java/util/concurrent/Callable"),
      handedTo = ClassReferences.HandedTo.of(indys, state.callDescriptors.toSeq, bootstrapBodies.toMap),
      stored = storedBodies(indys, state.puts.toSeq),
      lambdaTypes = lambdaTypes(indys),
      built = builtLines(indys, state.lineStarts.toSeq),
      alternatives = ClassReferences.Alternatives.of(indys, state.callDescriptors.toSeq, bootstrapBodies.toMap)
    )
  }

  /** Each lambda method built on ONE source line -> that line (one built on two lines is left out). */
  private def builtLines(indys: Seq[(Int, String, Int)], table: Seq[(Int, Int)]): Map[String, Int] = {
    val sorted = table.sortBy(_._1)
    indys
      .flatMap { case (bootstrap, _, at) => bootstrapBodies.get(bootstrap).map(_ -> lineAt(sorted, at)) }
      .groupMap(_._1)(_._2)
      .collect { case (lambda, lines) if lines.distinct.size == 1 && lines.forall(_ > 0) => lambda -> lines.max }
  }

  /** The lambda methods built as one of the interfaces `returned` (internal names). */
  private def bodiesOf(indys: Seq[(Int, String, Int)], returned: String*): Seq[String] =
    indys
      .collect {
        case (bootstrap, descriptor, _)
            if returned.exists(r => descriptor.endsWith(s")L$r;")) && bootstrapBodies.contains(bootstrap) =>
          bootstrapBodies(bootstrap)
      }
      .distinct
      .toSeq

  /** The lambdas built and at once written to a field: an invokedynamic is 5 bytes; a cast (3) may sit between it and
    * the field write.
    */
  private def storedBodies(indys: Seq[(Int, String, Int)], puts: Seq[Int]): Seq[String] =
    indys
      .collect {
        case (bootstrap, _, at)
            if bootstrapBodies.contains(bootstrap) && puts.exists(q => q == at + 5 || q == at + 8) =>
          bootstrapBodies(bootstrap)
      }
      .distinct
      .toSeq

  /** Each lambda built -> the functional interface it is built as (`scala.Function1`, dotted). */
  private def lambdaTypes(indys: Seq[(Int, String, Int)]): Map[String, String] =
    indys.collect {
      case (bootstrap, descriptor, _) if bootstrapBodies.contains(bootstrap) =>
        bootstrapBodies(bootstrap) -> returnedInterface(descriptor).stripPrefix("L").stripSuffix(";").replace('/', '.')
    }.toMap

  private def use(name: String): Unit = { uses += name; method.uses += name }

  private def signature(index: Int): Unit =
    if (!muted && index > 0) pool.textOf(index).foreach(text => typesOf(text).foreach(use))

  private def classEntry(index: Int): Unit = if (!muted && index > 0 && pool.tags(index) == 7) {
    val name: String = pool.utf8(pool.first(index))
    if (name.startsWith("[")) signature(pool.first(index)) else use(name)
  }

  // a field write (putfield, putstatic) outside a constructor: the field's owner and name
  private def written(index: Int): Unit = {
    method.puts += method.pc
    if (!inConstructor && index > 0 && index < pool.size && pool.tags(index) == 9)
      rewritten += ((pool.className(pool.first(index)), pool.memberName(index)))
  }

  // a constant an instruction names: a class, a member (its owner and its type), a method type, an invokedynamic
  private def constant(index: Int): Unit = if (index > 0 && index < pool.size) pool.tags(index) match {
    case 7              => classEntry(index)
    case 9 | 10 | 11    => member(index)
    case 12             => signature(pool.second(index))
    case 16             => signature(pool.first(index))
    case 15             => constant(pool.first(index))
    case 17 | 18        => dynamic(index)
    case _              => ()
  }

  /** A field or method reference: what it reads or calls, then its owner and its type. */
  private def member(index: Int): Unit = {
    if (pool.tags(index) == 9) fieldConstant(index) else methodConstant(index)
    classEntry(pool.first(index)); constant(pool.second(index))
  }

  /** A dynamic constant or an invokedynamic (a lambda): then its name and type. */
  private def dynamic(index: Int): Unit = {
    if (pool.tags(index) == 18) lambdaConstant(index)
    constant(pool.second(index))
  }

  /** A field read of an object (`MODULE$`): the object's class. */
  private def fieldConstant(index: Int): Unit =
    if (pool.memberName(index) == "MODULE$") {
      modules += pool.className(pool.first(index))
      if (!inInitialiser) bodyModules += pool.className(pool.first(index))
    }

  /** A call: its owner and name, also as `owner#name()` when it takes no argument. */
  private def methodConstant(index: Int): Unit = {
    val call: String = pool.className(pool.first(index)) + "#" + pool.memberName(index)
    val descriptor: String = pool.memberDescriptor(index)
    val named = if (descriptor.startsWith("()")) Seq(call, call + "()") else Seq(call) // a call taking no argument, told apart
    calls ++= named
    method.calls ++= named
    method.callOffsets ++= named.map(_ -> method.pc)
    method.callDescriptors += ((call, method.pc, descriptor))
    if (!inInitialiser) bodyCalls ++= named
  }

  // an invokedynamic's lambda: the type its call site returns is the interface the lambda implements
  private def lambdaConstant(index: Int): Unit = {
    val descriptor: String = pool.memberDescriptor(index)
    val returned: String = returnedInterface(descriptor)
    if (returned.startsWith("L")) lambdas += returned.substring(1, returned.length - 1).replace('/', '.')
    method.indys += ((pool.first(index), descriptor, method.pc))
  }

  private def skip(n: Int): Unit = in.readFully(new Array[Byte](n))

  private def attributes(code: Boolean): Unit = {
    val n: Int = in.readUnsignedShort()
    (0 until n).foreach(_ => attribute(code))
  }

  /** One attribute: `code` says it is one of a Code attribute. */
  private def attribute(code: Boolean): Unit = {
    val name: String = pool.utf8(in.readUnsignedShort())
    val length: Int = in.readInt()
    name match {
      case "Signature"                                               => signature(in.readUnsignedShort())
      case "Code" if !code                                           => body()
      case "BootstrapMethods" if !code                               => bootstrapMethods()
      case "LineNumberTable" if code                                 => lineNumbers()
      case "LocalVariableTable" | "LocalVariableTypeTable" if code  => localVariables(name == "LocalVariableTable")
      case _                                                         => skip(length)
    }
  }

  private def bootstrapMethods(): Unit =
    (0 until in.readUnsignedShort()).foreach { n =>
      in.readUnsignedShort()
      val arguments: Seq[Int] = (0 until in.readUnsignedShort()).map(_ => in.readUnsignedShort())
      // a lambda's bootstrap: its second argument is the method handle of the lambda's body
      if (arguments.size > 1 && pool.tags(arguments(1)) == 15) bootstrapBodies(n) = pool.memberName(pool.first(arguments(1)))
    }

  private def lineNumbers(): Unit =
    (0 until in.readUnsignedShort()).foreach { _ =>
      val start: Int = in.readUnsignedShort(); method.lineStarts += (start -> in.readUnsignedShort())
    }

  /** A LocalVariableTable (`names`) or a LocalVariableTypeTable: the classes its types name, and the names. */
  private def localVariables(names: Boolean): Unit =
    (0 until in.readUnsignedShort()).foreach { _ =>
      val from: Int = in.readUnsignedShort()
      val length: Int = in.readUnsignedShort()
      val named: Int = in.readUnsignedShort()
      signature(in.readUnsignedShort())
      val slot: Int = in.readUnsignedShort()
      if (names) method.localNames += ((slot, from, from + length, pool.utf8(named)))
    }

  private def body(): Unit = {
    in.readUnsignedShort(); in.readUnsignedShort()
    val code = new Array[Byte](in.readInt())
    in.readFully(code)
    method.lineStarts.clear(); method.branchesAt.clear(); method.starts.clear(); method.localNames.clear()
    Instructions.walk(code, at => { method.pc = at; method.starts += at }, constant, written, at => method.branchesAt += at)
    // the exception table: where each range throws to; the caught class is a use
    val handlers = (0 until in.readUnsignedShort()).map { _ =>
      val handler = ControlFlow.Handler(in.readUnsignedShort(), in.readUnsignedShort(), in.readUnsignedShort())
      classEntry(in.readUnsignedShort())
      handler
    }
    attributes(code = true)
    val sorted = method.lineStarts.toSeq.sortBy(_._1)
    method.exclusive = ControlFlow.exclusiveLines(
      code,
      method.starts.toSeq,
      handlers,
      (method.callOffsets.map(_._2) ++ method.indys.map(_._3)).distinct.toSeq.map(at => at -> lineAt(sorted, at)))
    method.branches ++= byLine(method.lineStarts.toSeq, method.branchesAt.toSeq)
    method.operandsAt = ClassReferences.Operands.of(
      code,
      method.starts.toSeq,
      pool.operandText,
      pool.invoked,
      pool.fieldNamed,
      (slot, at) => localName(slot, at)
    )
  }

  /** The source's name of the local in `slot` at offset `at`, by the LocalVariableTable. */
  private def localName(slot: Int, at: Int): Option[String] =
    method.localNames.collectFirst {
      case (s, from, to, name) if s == slot && from <= at && at < to => ClassReferences.Operands.sourceName(name)
    }
}

private[bytecode] object ClassFileReader {

  def read(bytes: Array[Byte]): Compiled = {
    val in = new DataInputStream(new ByteArrayInputStream(bytes))
    if (in.readInt() != 0xcafebabe) throw new IllegalArgumentException("not a class file")
    in.readUnsignedShort(); in.readUnsignedShort()
    new ClassFileReader(in, ConstantPool.read(in)).classFile()
  }

  private def typesOf(signature: String): Seq[String] = new SignatureReader(signature).types

  /** The interface an invokedynamic's call site descriptor returns (`Lscala/Function1;`). */
  private def returnedInterface(descriptor: String): String = descriptor.substring(descriptor.indexOf(')') + 1)

  /** The mirror method a sealed parent's companion carries (`ordinal(x: Parent): Int`): read as no use. */
  private def isMirrorOrdinal(name: String, descriptor: String): Boolean =
    name == "ordinal" && descriptor.startsWith("(L") && descriptor.endsWith(")I") && descriptor.indexOf(
      ';') == descriptor.length - 3

  /** A body's `branches` (their offsets) by source line: `starts` (offset -> line, the LineNumberTable's) cut it into
    * runs, and a branch is on the line of the run holding it.
    */
  private def byLine(starts: Seq[(Int, Int)], branches: Seq[Int]): Seq[LineBranches] = {
    val runs: Seq[(Int, Int)] = starts.sortBy(_._1)
    branches
      .flatMap(at => runs.takeWhile(_._1 <= at).lastOption.map(_._2))
      .groupBy(identity)
      .map { case (line, on) => LineBranches(line, on.size) }
      .toSeq
      .sortBy(_.line)
  }

  /** The source line of a code offset: the line of the last entry of the line table `sorted` (by offset) starting at or
    * before it (0 when none does).
    */
  private def lineAt(sorted: Seq[(Int, Int)], offset: Int): Int =
    sorted.takeWhile(_._1 <= offset).lastOption.map(_._2).getOrElse(0)

  /** Each call at a code offset, placed on its source line ([[lineAt]]). */
  private def lineOf(calls: Seq[(String, Int)], table: Seq[(Int, Int)]): Seq[(String, Int)] = {
    val sorted = table.sortBy(_._1)
    calls.map { case (call, offset) => call -> lineAt(sorted, offset) }.distinct
  }

  /** Each call's descriptors by its `(owner#name, line)`: which overload it calls (two calls of one name on a line may be two). */
  private def descriptorsOf(calls: Seq[(String, Int, String)], table: Seq[(Int, Int)]): Map[(String, Int), Set[String]] = {
    val sorted = table.sortBy(_._1)
    calls
      .map { case (call, offset, descriptor) =>
        (call, lineAt(sorted, offset)) -> descriptor
      }
      .groupMap(_._1)(_._2)
      .map { case (key, descriptors) => key -> descriptors.toSet }
  }

  /** Each call's operands (see [[ClassReferences.Operands]]) by its `(call, line)`; a call named twice on one line with
    * different operands keeps none.
    */
  private def operandsOf(
      calls: Seq[(String, Int)],
      table: Seq[(Int, Int)],
      at: Map[Int, String]): Map[(String, Int), String] = {
    val sorted = table.sortBy(_._1)
    val found = calls.flatMap { case (call, offset) =>
      at.get(offset).map(text => (call, lineAt(sorted, offset)) -> text)
    }
    found.groupBy(_._1).view.mapValues(_.map(_._2).distinct).collect { case (key, Seq(only)) => key -> only }.toMap
  }
}
