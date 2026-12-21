package ratchets.bytecode

/** THE CLASSES A COMPILED CLASS USES, read from its class file: what project/CouplingAnalysis.scala adds to Zinc's
  * record for the classes of ONE source file. Zinc records a class->class dependency only between DIFFERENT source
  * files (its compiler bridge drops a dependency whose target is defined in the source being compiled, inheritance
  * aside), so two top-level classes sharing a file would otherwise use each other for free -- and moving a collaborator
  * into a class's file would lower its fan-out without lowering its coupling.
  *
  * A class's uses: its superclass and interfaces, its generic signature, every field's and method's type and generic
  * signature, and in every method body the classes its instructions name (`new`, a cast or `instanceof`, a field read
  * or write, a call -- its owner and its descriptor --, an invokedynamic's descriptor, a class literal, a caught
  * exception) and its local variables' types. Not read: annotations, the InnerClasses / NestMembers /
  * PermittedSubclasses bookkeeping (a sealed parent naming its children is no use of them), and the compiler's sum-type
  * mirror (a sealed parent's companion `ordinal(x)` testing `x` against every child) -- a synthetic, as `copy` and
  * `apply` are, with no dependency the source wrote.
  *
  * Each method also keeps what project/MixedEffects.scala places in the source (the `mixed`, `clock-reads`,
  * `repeat-reads` and `effect` measures): each call on its source line, the operands it reads, and the lambdas it
  * builds -- as tasks, as thunks, and where each is handed.
  *
  * Compiled twice, as Coupling.scala is: into the build (sbt 2's Scala 3) and into common's tests (CouplingSpec,
  * MixedEffectsSpec).
  */
object ClassReferences {

  /** A class file's own class (binary name, dotted: `services.Foo$Bar`), the classes it uses (binary names too), and
    * its [[Shape]]: what Coupling.Collaborators reads to tell a data type from a collaborator.
    */
  final case class Compiled(name: String, uses: Set[String], shape: Shape = Shape.empty) {

    /** This class less its methods' branches and call sites: what the coupling measure's heap keeps of 19,000 class
      * files once their source's written code is read (project/WrittenCode.scala); the effect sites read their own
      * copy.
      */
    def withoutBodies: Compiled = copy(shape = shape.copy(methods = shape.methods.map(_.withoutBody)))
  }

  /** A field: its name, whether it is static and final, and the classes its type names (descriptor and generic
    * signature; binary names, dotted).
    */
  final case class Field(name: String, isStatic: Boolean, isFinal: Boolean, types: Seq[String])

  /** What a class file says of its class's kind and behaviour: its superclass and interfaces, whether it is an
    * interface or abstract, its fields, the methods its bodies call (`owner#name`, the owner's binary name dotted; one
    * taking no argument also as `owner#name()`: `Instant.now()`, not `Instant.now(clock)`) and the objects they read
    * (the owners of every `MODULE$` read: a Scala object's module class), its own fields a method other than a
    * constructor or static initialiser writes (`rewritten`: a `var`'s, or a hand-rolled cache's), and the calls only
    * its constructors, static initialiser or (a trait) `$init$` make and the objects only they read
    * (`initialisationCalls`, `initialisationModules`: an object's `val example = Instant.now()`), and the interfaces
    * its lambdas implement (`lambdas`: a type class's instances written as `x => ...`), and each of its methods' own
    * uses (`methods`: what ExemptionSlack reads to tell which collaborators each method touches).
    */
  final case class Shape(
      superName: String,
      interfaces: Seq[String],
      isInterface: Boolean,
      isAbstract: Boolean,
      fields: Seq[Field],
      calls: Set[String],
      modules: Set[String],
      rewritten: Set[String] = Set.empty,
      initialisationCalls: Set[String] = Set.empty,
      initialisationModules: Set[String] = Set.empty,
      lambdas: Set[String] = Set.empty,
      methods: Seq[Method] = Nil)
  object Shape {
    val empty: Shape =
      Shape("java.lang.Object", Nil, isInterface = false, isAbstract = false, Nil, Set.empty, Set.empty)
  }

  /** One method: its name and descriptor, whether it is private, the classes its signature and body name (binary names,
    * dotted) and the calls its body makes (`owner#name`, as [[Shape]]'s). A lambda's body is a method of its own
    * (`run$$anonfun$1`). `flags`: its access flags (what project/DeadCode.scala reads a public, non-synthetic method
    * by). `branches`: its body's by source line (what project/WrittenCode.scala tells written code from a macro's by).
    * `sites`: each call its body makes (`owner#name`) with the source line it is on (the LineNumberTable's; 0 without
    * one) -- what project/MixedEffects.scala places in the source's methods. `tasks`: the lambda methods its body
    * builds as a `java.lang.Runnable` or `java.util.concurrent.Callable` (what a scheduler or executor is handed), by
    * name. `thunks`: the lambda methods its body builds as a `scala.Function0` (a by-name argument, a `() => ...`), by
    * name. `operands`: for a call of `sites` (its `(owner#name, line)`), what its receiver and arguments read,
    * [[Operands]]'s text (absent when nothing is resolved). `handedTo`: each lambda the body builds (by name) -> the
    * first later call taking a value of the lambda's functional type ([[HandedTo]]). `stored`: the lambdas the body
    * builds and at once writes to a field (kept, not run). `lambdaTypes`: each lambda the body builds -> the functional
    * interface it is built as (`scala.Function1`).
    */
  final case class Method(
      name: String,
      descriptor: String,
      isPrivate: Boolean,
      uses: Set[String],
      calls: Set[String],
      flags: Int = 0,
      branches: Seq[LineBranches] = Nil,
      sites: Seq[(String, Int)] = Nil,
      thunks: Seq[String] = Nil,
      tasks: Seq[String] = Nil,
      operands: Map[(String, Int), String] = Map.empty,
      handedTo: Map[String, String] = Map.empty,
      stored: Seq[String] = Nil,
      lambdaTypes: Map[String, String] = Map.empty) {

    /** The first and last source line its body's calls are on (0 and 0 without a line table). */
    def lines: (Int, Int) = {
      val on = sites.map(_._2).filter(_ > 0)
      if (on.isEmpty) (0, 0) else (on.min, on.max)
    }

    /** Its uses and calls alone: what the coupling measure reads of it. */
    def withoutBody: Method = copy(
      branches = Nil,
      sites = Nil,
      thunks = Nil,
      tasks = Nil,
      operands = Map.empty,
      handedTo = Map.empty,
      stored = Nil,
      lambdaTypes = Map.empty)
  }

  /** The call each lambda a method builds is handed to: the first call after the `invokedynamic` building it whose
    * descriptor takes the lambda's functional interface. Approximate by order, never by data flow; `owner#name` as a
    * call is named.
    */
  object HandedTo {
    private val JavaFunction = "Lscala/runtime/function/J(?:Procedure|Function)(\\d+);".r

    /** A Unit-returning or specialised lambda is built as a `JProcedureN` / `JFunctionN`, which a call takes as
      * `scala.FunctionN`.
      */
    private def scalaFunction(interface: String): String = interface match {
      case JavaFunction(arity) => s"Lscala/Function$arity;"
      case other               => other
    }

    def of(
        indys: Seq[(Int, String, Int)],
        calls: Seq[(String, Int, String)],
        bodies: Map[Int, String]): Map[String, String] =
      indys.flatMap { case (bootstrap, descriptor, at) =>
        val interface = scalaFunction(descriptor.substring(descriptor.indexOf(')') + 1))
        for {
          body <- bodies.get(bootstrap)
          (callee, _, _) <- calls.sortBy(_._2).find { case (_, pc, taken) =>
            pc > at && taken.takeWhile(_ != ')').contains(interface)
          }
        } yield body -> callee
      }.toMap
  }

  /** The branches a method body takes on one source line (each conditional jump, each switch once), as its
    * LineNumberTable places them. A macro's expansion sits on the line of the call that expands it.
    */
  final case class LineBranches(line: Int, branches: Int)

  /** The mirror method a sealed parent's companion carries (`ordinal(x: Parent): Int`): read as no use. */
  private def isMirrorOrdinal(name: String, descriptor: String): Boolean =
    name == "ordinal" && descriptor.startsWith("(L") && descriptor.endsWith(")I") && descriptor.indexOf(
      ';') == descriptor.length - 3

  def read(bytes: Array[Byte]): Compiled = {
    val in = new java.io.DataInputStream(new java.io.ByteArrayInputStream(bytes))
    if (in.readInt() != 0xcafebabe) throw new IllegalArgumentException("not a class file")
    in.readUnsignedShort(); in.readUnsignedShort()
    val count: Int = in.readUnsignedShort()
    val tags = new Array[Int](count)
    val first = new Array[Int](count)
    val second = new Array[Int](count)
    val utf8 = new Array[String](count)
    var i = 1
    while (i < count) {
      val tag: Int = in.readUnsignedByte()
      tags(i) = tag
      tag match {
        case 1                          => utf8(i) = in.readUTF()
        case 7 | 8 | 16 | 19 | 20       => first(i) = in.readUnsignedShort()
        case 3 | 4                      => first(i) = in.readInt()
        case 5 | 6                      => in.readLong(); i += 1
        case 9 | 10 | 11 | 12 | 17 | 18 => first(i) = in.readUnsignedShort(); second(i) = in.readUnsignedShort()
        case 15                         => in.readUnsignedByte(); first(i) = in.readUnsignedShort()
        case other                      => throw new IllegalArgumentException(s"constant pool tag $other")
      }
      i += 1
    }
    val uses = Set.newBuilder[String]
    val calls = Set.newBuilder[String]
    // the calls a method other than a constructor or static initialiser makes
    val bodyCalls = Set.newBuilder[String]
    val bodyModules = Set.newBuilder[String]
    val lambdas = Set.newBuilder[String]
    var inInitialiser = false
    val modules = Set.newBuilder[String]
    var muted = false
    var inConstructor = false
    // the branches of the method being read, by source line (emptied as each method starts)
    val methodBranches = scala.collection.mutable.ArrayBuffer.empty[LineBranches]
    val rewritten = Set.newBuilder[(String, String)]
    // the method being read: its uses and calls (emptied as each method starts, kept as it ends)
    val methodUses = scala.collection.mutable.Set.empty[String]
    val methodCalls = scala.collection.mutable.Set.empty[String]
    // the instruction being read (its code offset), each call's offset, and the line table's (offset, line) entries
    var pc = 0
    val callOffsets = scala.collection.mutable.ArrayBuffer.empty[(String, Int)]
    val starts = scala.collection.mutable.ArrayBuffer.empty[Int]
    // the method's LocalVariableTable: (slot, first offset, offset past the last, name)
    val localNames = scala.collection.mutable.ArrayBuffer.empty[(Int, Int, Int, String)]
    var operandsAt: Map[Int, String] = Map.empty
    // the invokedynamics of the method being read (bootstrap index, call site descriptor, offset), its calls with their
    // offset and descriptor in order (what takes a lambda it builds), its field writes' offsets (what keeps a lambda
    // built just before), and each bootstrap method's lambda body (read after the methods: the attribute is the class's)
    var methodIndys = scala.collection.mutable.ArrayBuffer.empty[(Int, String, Int)]
    var methodCallDescriptors = scala.collection.mutable.ArrayBuffer.empty[(String, Int, String)]
    var methodPuts = scala.collection.mutable.ArrayBuffer.empty[Int]
    val bootstrapBodies = scala.collection.mutable.Map.empty[Int, String]
    def use(name: String): Unit = { uses += name; methodUses += name }
    // a field write (putfield, putstatic) outside a constructor: the field's owner and name
    def written(index: Int): Unit = {
      methodPuts += pc
      if (!inConstructor && index > 0 && index < count && tags(index) == 9)
        rewritten += ((className(first(index)), memberName(index)))
    }
    def className(index: Int): String = utf8(first(index)).replace('/', '.')
    def memberName(index: Int): String = utf8(first(second(index)))
    def signature(index: Int): Unit =
      if (!muted && index > 0 && utf8(index) != null) Signatures.types(utf8(index)).foreach(use)
    def classEntry(index: Int): Unit = if (!muted && index > 0 && tags(index) == 7) {
      val name: String = utf8(first(index))
      if (name.startsWith("[")) signature(first(index)) else use(name)
    }
    // a constant an instruction names: a class, a member (its owner and its type), a method type, an invokedynamic
    def constant(index: Int): Unit = if (index > 0 && index < count) tags(index) match {
      case 7           => classEntry(index)
      case 9 | 10 | 11 =>
        if (tags(index) == 9) {
          if (memberName(index) == "MODULE$") {
            modules += className(first(index))
            if (!inInitialiser) bodyModules += className(first(index))
          }
        } else {
          val call: String = className(first(index)) + "#" + memberName(index)
          val named =
            if (utf8(second(second(index))).startsWith("()")) Seq(call, call + "()")
            else Seq(call) // a call taking no argument, told apart
          calls ++= named
          methodCalls ++= named
          callOffsets ++= named.map(_ -> pc)
          methodCallDescriptors += ((call, pc, utf8(second(second(index)))))
          if (!inInitialiser) bodyCalls ++= named
        }
        classEntry(first(index)); constant(second(index))
      case 12      => signature(second(index))
      case 16      => signature(first(index))
      case 15      => constant(first(index))
      case 17 | 18 =>
        // an invokedynamic's lambda: the type its call site returns is the interface the lambda implements
        if (tags(index) == 18) {
          val descriptor: String = utf8(second(second(index)))
          val returned: String = descriptor.substring(descriptor.indexOf(')') + 1)
          if (returned.startsWith("L")) lambdas += returned.substring(1, returned.length - 1).replace('/', '.')
          methodIndys += ((first(index), descriptor, pc))
        }
        constant(second(index))
      case _ => ()
    }
    // what a constant-pool entry reads as an operand (a string, an int or a class; "?" for any other), and an invoke's
    // callee and descriptor, and a field's `owner.name`
    def constantText(index: Int): String = tags(index) match {
      case 8 => "\"" + Operands.clean(utf8(first(index)))
      case 3 => "#" + first(index)
      case 7 => "class " + className(index)
      case _ => "?"
    }
    // an invokedynamic names no class: its call site is `dynamic#<name>`
    def invoked(index: Int): (String, String) =
      (
        (if (tags(index) == 18) "dynamic" else className(first(index))) + "#" + memberName(index),
        utf8(second(second(index))))
    def fieldNamed(index: Int): String = className(first(index)) + "." + memberName(index)
    def skip(n: Int): Unit = in.readFully(new Array[Byte](n))
    // the body being read: where each source line's code starts, and where each branch is
    val lineStarts = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]
    val branchesAt = scala.collection.mutable.ArrayBuffer.empty[Int]
    def attributes(code: Boolean): Unit = {
      val n: Int = in.readUnsignedShort()
      (0 until n).foreach { _ =>
        val name: String = utf8(in.readUnsignedShort())
        val length: Int = in.readInt()
        name match {
          case "Signature"                 => signature(in.readUnsignedShort())
          case "Code" if !code             => body()
          case "BootstrapMethods" if !code =>
            (0 until in.readUnsignedShort()).foreach { n =>
              in.readUnsignedShort()
              val arguments: Seq[Int] = (0 until in.readUnsignedShort()).map(_ => in.readUnsignedShort())
              // a lambda's bootstrap: its second argument is the method handle of the lambda's body
              if (arguments.size > 1 && tags(arguments(1)) == 15) bootstrapBodies(n) = memberName(first(arguments(1)))
            }
          case "LineNumberTable" if code =>
            val entries: Int = in.readUnsignedShort()
            (0 until entries).foreach { _ =>
              val start: Int = in.readUnsignedShort(); lineStarts += (start -> in.readUnsignedShort())
            }
          case "LocalVariableTable" | "LocalVariableTypeTable" if code =>
            val entries: Int = in.readUnsignedShort()
            (0 until entries).foreach { _ =>
              val from: Int = in.readUnsignedShort()
              val length: Int = in.readUnsignedShort()
              val named: Int = in.readUnsignedShort()
              signature(in.readUnsignedShort())
              val slot: Int = in.readUnsignedShort()
              if (name == "LocalVariableTable") localNames += ((slot, from, from + length, utf8(named)))
            }
          case _ => skip(length)
        }
      }
    }
    def body(): Unit = {
      in.readUnsignedShort(); in.readUnsignedShort()
      val code = new Array[Byte](in.readInt())
      in.readFully(code)
      lineStarts.clear(); branchesAt.clear(); starts.clear(); localNames.clear()
      instructions(code, at => { pc = at; starts += at }, constant, written, at => branchesAt += at)
      val handlers: Int = in.readUnsignedShort()
      (0 until handlers).foreach { _ =>
        in.readUnsignedShort(); in.readUnsignedShort(); in.readUnsignedShort(); classEntry(in.readUnsignedShort())
      }
      attributes(code = true)
      methodBranches ++= byLine(lineStarts.toSeq, branchesAt.toSeq)
      operandsAt = Operands.of(
        code,
        starts.toSeq,
        constantText,
        invoked,
        fieldNamed,
        (slot, at) =>
          localNames.collectFirst {
            case (s, from, to, name) if s == slot && from <= at && at < to => Operands.sourceName(name)
          }
      )
    }
    val access: Int = in.readUnsignedShort()
    val self: Int = in.readUnsignedShort()
    val superIndex: Int = in.readUnsignedShort()
    classEntry(superIndex)
    val interfaces: Seq[String] = (0 until in.readUnsignedShort()).map { _ =>
      val i: Int = in.readUnsignedShort(); classEntry(i); className(i)
    }
    val fields: Seq[Field] = (0 until in.readUnsignedShort()).map { _ =>
      val flags: Int = in.readUnsignedShort()
      val fieldName: String = utf8(in.readUnsignedShort())
      val descriptor: Int = in.readUnsignedShort()
      signature(descriptor)
      // the field's type: its descriptor, and its generic signature
      var generic: Seq[String] = Nil
      (0 until in.readUnsignedShort()).foreach { _ =>
        val attribute: String = utf8(in.readUnsignedShort())
        val length: Int = in.readInt()
        if (attribute == "Signature") {
          val index: Int = in.readUnsignedShort(); signature(index); generic = Signatures.types(utf8(index))
        } else skip(length)
      }
      val types: Seq[String] = (Signatures.types(utf8(descriptor)) ++ generic).map(_.replace('/', '.')).distinct
      Field(fieldName, (flags & 0x0008) != 0, (flags & 0x0010) != 0, types)
    }
    // each method's invokedynamics, calls with descriptors and field writes: its lambdas are named once the class's
    // BootstrapMethods attribute (after the methods) is read
    val lambdaSites = scala.collection.mutable.ArrayBuffer.empty[(
        scala.collection.mutable.ArrayBuffer[(Int, String, Int)],
        scala.collection.mutable.ArrayBuffer[(String, Int, String)],
        scala.collection.mutable.ArrayBuffer[Int])]
    val read: Seq[Method] = (0 until in.readUnsignedShort()).map { _ =>
      val flags: Int = in.readUnsignedShort()
      val name: String = utf8(in.readUnsignedShort())
      // a constructor, a static initialiser, or a trait val's setter (Scala 3's `<trait>$_setter_$<val>_$eq`, which the
      // trait's `$init$` calls once from the implementing class's constructor): initialisation, no rewrite
      inInitialiser =
        name == "<init>" || name == "<clinit>" || name == "$init$" // `$init$`: a trait's vals, initialised
      inConstructor = inInitialiser || name.contains("$_setter_$")
      val descriptor: Int = in.readUnsignedShort()
      methodUses.clear(); methodCalls.clear(); methodBranches.clear(); callOffsets.clear(); lineStarts.clear()
      operandsAt = Map.empty
      methodIndys = scala.collection.mutable.ArrayBuffer.empty
      methodCallDescriptors = scala.collection.mutable.ArrayBuffer.empty
      methodPuts = scala.collection.mutable.ArrayBuffer.empty
      lambdaSites += ((methodIndys, methodCallDescriptors, methodPuts))
      // the mirror's signature and body are the compiler's, not the source's: read past them
      muted = isMirrorOrdinal(name, utf8(descriptor))
      signature(descriptor); attributes(code = false)
      muted = false
      Method(
        name,
        utf8(descriptor),
        (flags & 0x0002) != 0,
        methodUses.toSet.map(_.replace('/', '.')),
        methodCalls.toSet,
        flags,
        methodBranches.toList,
        lineOf(callOffsets.toSeq, lineStarts.toSeq),
        operands = operandsOf(callOffsets.toSeq, lineStarts.toSeq, operandsAt)
      )
    }
    attributes(code = false)
    val methods: Seq[Method] = read.zip(lambdaSites).map { case (m, (indys, callDescriptors, puts)) =>
      def bodiesOf(returned: String*): Seq[String] =
        indys
          .collect {
            case (bootstrap, descriptor, _)
                if returned.exists(r => descriptor.endsWith(s")L$r;")) && bootstrapBodies.contains(bootstrap) =>
              bootstrapBodies(bootstrap)
          }
          .distinct
          .toSeq
      m.copy(
        thunks = bodiesOf("scala/Function0"),
        tasks = bodiesOf("java/lang/Runnable", "java/util/concurrent/Callable"),
        handedTo = HandedTo.of(indys.toSeq, callDescriptors.toSeq, bootstrapBodies.toMap),
        // an invokedynamic is 5 bytes; a cast (3) may sit between it and the field write
        stored = indys
          .collect {
            case (bootstrap, _, at)
                if bootstrapBodies.contains(bootstrap) && puts.exists(q => q == at + 5 || q == at + 8) =>
              bootstrapBodies(bootstrap)
          }
          .distinct
          .toSeq,
        lambdaTypes = indys.collect {
          case (bootstrap, descriptor, _) if bootstrapBodies.contains(bootstrap) =>
            bootstrapBodies(bootstrap) -> descriptor
              .substring(descriptor.indexOf(')') + 1)
              .stripPrefix("L")
              .stripSuffix(";")
              .replace('/', '.')
        }.toMap
      )
    }
    val name: String = className(self)
    val shape = Shape(
      if (superIndex > 0) className(superIndex) else "",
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
      methods
    )
    Compiled(name, uses.result().map(_.replace('/', '.')) - name, shape)
  }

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

  /** Each call at a code offset, placed on its source line: the line of the last line-table entry starting at or before
    * it (0 when none does).
    */
  private def lineOf(calls: Seq[(String, Int)], table: Seq[(Int, Int)]): Seq[(String, Int)] = {
    val sorted = table.sortBy(_._1)
    calls.map { case (call, offset) =>
      call -> sorted.takeWhile(_._1 <= offset).lastOption.map(_._2).getOrElse(0)
    }.distinct
  }

  /** Each call's operands (see [[Operands]]) by its `(call, line)`; a call named twice on one line with different
    * operands keeps none.
    */
  private def operandsOf(
      calls: Seq[(String, Int)],
      table: Seq[(Int, Int)],
      at: Map[Int, String]): Map[(String, Int), String] = {
    val sorted = table.sortBy(_._1)
    val found = calls.flatMap { case (call, offset) =>
      at.get(offset).map(text => (call, sorted.takeWhile(_._1 <= offset).lastOption.map(_._2).getOrElse(0)) -> text)
    }
    found.groupBy(_._1).view.mapValues(_.map(_._2).distinct).collect { case (key, Seq(only)) => key -> only }.toMap
  }

  /** Every constant-pool index a method body's instructions name, handed to `constant` (each instruction's offset to
    * `offset` first); a field write's to `written` too; the offset of each branch (a conditional jump, a switch) to
    * `branch`.
    */
  private def instructions(
      code: Array[Byte],
      offset: Int => Unit,
      constant: Int => Unit,
      written: Int => Unit,
      branch: Int => Unit): Unit = {
    def u1(at: Int): Int = code(at) & 0xff
    def u2(at: Int): Int = (u1(at) << 8) | u1(at + 1)
    def s4(at: Int): Int = (u2(at) << 16) | u2(at + 2)
    var pc = 0
    while (pc < code.length) {
      offset(pc)
      val op: Int = u1(pc)
      pc += (op match {
        case 0x12        => constant(u1(pc + 1)); 2
        case 0xb3 | 0xb5 => constant(u2(pc + 1)); written(u2(pc + 1)); 3
        case 0x13 | 0x14 | 0xb2 | 0xb4 | 0xb6 | 0xb7 | 0xb8 | 0xbb | 0xbd | 0xc0 | 0xc1 => constant(u2(pc + 1)); 3
        case 0xb9 | 0xba                                                                => constant(u2(pc + 1)); 5
        case 0xc5                                                                       => constant(u2(pc + 1)); 4
        case 0x10 | 0x15 | 0x16 | 0x17 | 0x18 | 0x19 | 0x36 | 0x37 | 0x38 | 0x39 | 0x3a | 0xa9 | 0xbc => 2
        case 0xc6 | 0xc7                                                                              => branch(pc); 3
        case b if b >= 0x99 && b <= 0xa6                                                              => branch(pc); 3
        case 0x11 | 0x84 | 0xa7 | 0xa8                                                                => 3
        case 0xc8 | 0xc9                                                                              => 5
        case 0xc4 => if (u1(pc + 1) == 0x84) 6 else 4
        case 0xaa =>
          branch(pc)
          val at: Int = pc + 1 + (3 - (pc % 4))
          12 + (s4(at + 8) - s4(at + 4) + 1) * 4 + (at - pc)
        case 0xab =>
          branch(pc)
          val at: Int = pc + 1 + (3 - (pc % 4))
          8 + s4(at + 4) * 8 + (at - pc)
        case _ => 1
      })
    }
  }

  /** WHAT A CALL'S RECEIVER AND ARGUMENTS READ, from the bytecode: a backward parse of the operand stack at each invoke
    * over the simple producers -- a local variable (`L:name`, by the LocalVariableTable), a static field
    * (`S:owner.name`), a field of an operand (`L:this.name`), a string (`"text`), an int (`#5`), `null`, an object made
    * in place by a constructor or a companion's `apply` (`N:class`, its arguments not read: two classes are two values)
    * -- through a cast. A string concatenation or any other call's result is `?` and its own operands are skipped. Any
    * other producer (arithmetic, an array built, a branch join) is `?` and ends the parse: not statically resolved. The
    * text is the receiver (none for a static call) then the arguments, comma-joined, empty when every operand is `?`.
    * Two reads of one source differ only where both operands are resolved and unequal (quality's MixedMethods).
    */
  object Operands {

    /** A local's name as the source wrote it: the compiler's copies of one local (a lambda's captured `path$1`,
      * `path$2`) are one local.
      */
    def sourceName(name: String): String = name.replaceFirst("\\$\\d+$", "")

    /** A constant's text without the characters the sites file separates by. */
    def clean(text: String): String = text.map(c => if (c == ',' || c == '\t' || c == '\n' || c == '\r') '_' else c)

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

    /** Each invoke's offset -> its operands' text, for the instruction offsets `starts` of `code`. */
    def of(
        code: Array[Byte],
        starts: Seq[Int],
        constant: Int => String,
        invoked: Int => (String, String),
        field: Int => String,
        local: (Int, Int) => Option[String]): Map[Int, String] = {
      def u1(at: Int): Int = code(at) & 0xff
      def u2(at: Int): Int = (u1(at) << 8) | u1(at + 1)
      val unknown = ("?", -1)
      def operandCount(at: Int): Int = {
        val (_, descriptor) = invoked(u2(at + 1))
        argumentCount(descriptor) + (if (u1(at) == 0xb8 || u1(at) == 0xba) 0 else 1)
      }
      // the object a constructor call at instruction `i` made (`new C; dup; arguments; invokespecial C.<init>`): `N:C`,
      // its arguments skipped. Two objects of different classes are never the same value.
      def constructed(i: Int): (String, Int) = {
        var before = i - 1
        (1 until operandCount(starts(i))).foreach { _ => if (before >= 0) before = operand(before)._2 }
        if (before >= 1 && u1(starts(before)) == 0x59 && u1(starts(before - 1)) == 0xbb)
          ("N:" + invoked(u2(starts(i) + 1))._1.stripSuffix("#<init>"), before - 2)
        else unknown
      }
      // the object a companion's `apply` at instruction `i` made (`C$.MODULE$; arguments; invokevirtual C$.apply`): `N:C`,
      // as for a constructor
      def applied(i: Int): (String, Int) = {
        var before = i - 1
        (1 until operandCount(starts(i))).foreach { _ => if (before >= 0) before = operand(before)._2 }
        if (before >= 0 && u1(starts(before)) == 0xb2)
          ("N:" + invoked(u2(starts(i) + 1))._1.stripSuffix("$#apply"), before - 1)
        // a companion reached through a call (`Predef.Map.apply(..)`) is no made object: a call's result, its receiver skipped
        else if (before >= 0) ("?", operand(before)._2)
        else unknown
      }
      // an array built in place, as a varargs call's (`new T[n]; dup; 0; a; aastore; dup; 1; b; aastore`): its elements are
      // skipped one by one, back to the `anewarray` -- unresolved, but the operands before it stay resolved. `i` is the
      // last `aastore`: its value, its index, the `dup` of the array, then the array so far.
      def storedArray(i: Int): (String, Int) = {
        val afterIndex = operand(operand(i - 1)._2)._2
        if (afterIndex >= 1 && u1(starts(afterIndex)) == 0x59) ("?", operand(afterIndex - 1)._2) else unknown
      }
      // the operand ending at instruction `i`: its text and the instruction before it (-1 when it is not resolved)
      def operand(i: Int): (String, Int) = if (i < 0) unknown
      else {
        val at = starts(i)
        u1(at) match {
          case op if op >= 0x2a && op <= 0x2d => (local(op - 0x2a, at).fold("?")("L:" + _), i - 1)
          case 0x19                           => (local(u1(at + 1), at).fold("?")("L:" + _), i - 1)
          case 0x01                           => ("null", i - 1)
          case op if op >= 0x02 && op <= 0x08 => (s"#${op - 3}", i - 1)
          case 0x10                           => (s"#${code(at + 1)}", i - 1)
          case 0x12                           => (constant(u1(at + 1)), i - 1)
          case 0x13                           => (constant(u2(at + 1)), i - 1)
          case 0xb2                           => (s"S:${field(u2(at + 1))}", i - 1)
          case 0xb4                           =>
            val (receiver, before) = operand(i - 1)
            val named: String = field(u2(at + 1))
            (if (receiver == "?") "?" else s"$receiver.${named.substring(named.lastIndexOf('.') + 1)}", before)
          case 0xc0 => operand(i - 1)
          // a producer taking one operand and giving one back: an array of that size, a length, a type test --
          // unresolved, its operand skipped
          case 0xbc | 0xbd | 0xbe | 0xc1                          => ("?", operand(i - 1)._2)
          case 0x53                                               => storedArray(i)
          case 0xb7 if invoked(u2(at + 1))._1.endsWith("#<init>") => constructed(i)
          case 0xb6 if invoked(u2(at + 1))._1.endsWith("$#apply") => applied(i)
          case 0xb6 | 0xb7 | 0xb8 | 0xb9 | 0xba                   =>
            // a call's result (a string concatenation's too) is unresolved, its own operands skipped
            var before = i - 1
            (0 until operandCount(at)).foreach { _ => if (before >= 0) before = operand(before)._2 }
            ("?", before)
          case _ => unknown
        }
      }
      starts.indices
        .collect {
          case i if u1(starts(i)) >= 0xb6 && u1(starts(i)) <= 0xb9 =>
            val at = starts(i)
            var before = i - 1
            val operands = (0 until operandCount(at)).map { _ =>
              if (before < 0) "?"
              else {
                val (text, next) = operand(before)
                before = next
                text
              }
            }.reverse
            at -> (if (operands.forall(_ == "?")) "" else operands.mkString(","))
        }
        .filter(_._2.nonEmpty)
        .toMap
    }
  }

  /** The classes a descriptor or a generic signature names (internal names, `a/b/C`; an inner class of a generic outer,
    * `La/Outer<TT;>.Inner;`, as `a/Outer$Inner`). Type variables, primitives and wildcards name none.
    */
  object Signatures {
    def types(s: String): Seq[String] = {
      val out = Seq.newBuilder[String]
      var i = 0
      def at(c: Char): Boolean = i < s.length && s.charAt(i) == c
      def until(stops: String): String = {
        val from = i; while (i < s.length && stops.indexOf(s.charAt(i)) < 0) i += 1; s.substring(from, i)
      }
      def arguments(): Unit = {
        i += 1
        while (i < s.length && !at('>')) { if (at('+') || at('-')) i += 1; if (at('*')) i += 1 else reference() }
        i += 1
      }
      def reference(): Unit =
        if (at('L')) {
          i += 1
          var name: String = until(";<.")
          out += name
          if (at('<')) arguments()
          while (at('.')) {
            i += 1
            name = name + "$" + until(";<.")
            out += name
            if (at('<')) arguments()
          }
          i += 1
        } else if (at('T')) { until(";"); i += 1 }
        else if (at('[')) { i += 1; reference() }
        else i += 1
      if (at('<')) { // formal type parameters: `Name:ClassBound:InterfaceBound...`
        i += 1
        while (i < s.length && !at('>')) {
          until(":")
          while (at(':')) { i += 1; if (at('L') || at('T') || at('[')) reference() }
        }
        i += 1
      }
      while (i < s.length) reference()
      out.result()
    }
  }
}
