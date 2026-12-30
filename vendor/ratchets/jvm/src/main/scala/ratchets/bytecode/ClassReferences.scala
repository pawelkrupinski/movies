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
  */
object ClassReferences {

  /** A class file's own class (binary name, dotted: `services.Foo$Bar`), the classes it uses (binary names too), and
    * its [[Shape]]: what Collaborators reads to tell a data type from a collaborator.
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
    * interface it is built as (`scala.Function1`). `siteDescriptors`: each call of `sites` (its `(owner#name, line)`,
    * the name without `()`) -> the descriptors it is called with: which of two overloads of one name it calls.
    * `exclusive`: each line holding a call or building a lambda -> the lines whose calls and lambdas no run of the body
    * executes together with its own (the arms of one `match`: [[ControlFlow]]); a line exclusive with none is absent.
    * `built`: each lambda method the body builds on one source line -> that line. `alternatives`: each lambda the body
    * hands, with at least one other, to one call of a combinator running at most one of them ([[Alternatives]]) -> that
    * call and the lambda's place among them.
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
      lambdaTypes: Map[String, String] = Map.empty,
      siteDescriptors: Map[(String, Int), Set[String]] = Map.empty,
      exclusive: Map[Int, Set[Int]] = Map.empty,
      built: Map[String, Int] = Map.empty,
      alternatives: Map[String, Alternatives.Arm] = Map.empty) {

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
      lambdaTypes = Map.empty,
      siteDescriptors = Map.empty,
      exclusive = Map.empty,
      built = Map.empty,
      alternatives = Map.empty)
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

    /** [[scalaFunction]], and a primitive-specialised lambda (`scala.runtime.java8.JFunction1$mcZI$sp`, an `Int => Boolean`)
      * as the `scala.FunctionN` a call takes it as. Only [[Alternatives]] reads lambdas so: `of` leaving them out moves
      * what the effect index runs, a change of its own.
      */
    private[ClassReferences] def anyScalaFunction(interface: String): String = interface match {
      case SpecialisedFunction(arity) => s"Lscala/Function$arity;"
      case other                      => scalaFunction(other)
    }

    private val SpecialisedFunction = "Lscala/runtime/java8/JFunction(\\d+)\\$mc[^;]*\\$sp;".r

    def of(
        indys: Seq[(Int, String, Int)],
        calls: Seq[(String, Int, String)],
        bodies: Map[Int, String]): Map[String, String] =
      handed(indys, calls, bodies, scalaFunction).map { case (body, _, (callee, _)) => body -> callee }.toMap

    /** Each lambda built (its body, the offset building it) with the call it is handed to (`owner#name`, offset): the
      * first taking its interface, as `interfaceOf` names the type a call takes it as.
      */
    private[ClassReferences] def handed(
        indys: Seq[(Int, String, Int)],
        calls: Seq[(String, Int, String)],
        bodies: Map[Int, String],
        interfaceOf: String => String): Seq[(String, Int, (String, Int))] = {
      val ordered = calls.sortBy(_._2)
      indys.flatMap { case (bootstrap, descriptor, at) =>
        val interface = interfaceOf(descriptor.substring(descriptor.indexOf(')') + 1))
        for {
          body <- bodies.get(bootstrap)
          (callee, pc, _) <- ordered.find { case (_, pc, taken) => pc > at && taken.takeWhile(_ != ')').contains(interface) }
        } yield (body, at, callee -> pc)
      }
    }
  }

  /** THE LAMBDAS OF ONE CALL AT MOST ONE OF WHICH RUNS: two or more lambdas a body builds and hands ([[HandedTo]], by
    * order) to one call of a known combinator taking alternatives -- an `Either`'s, `Option`'s or `Try`'s `fold` (one
    * side runs), a `Future`'s two-function `transform` (the success function or the failure's). Which lambda such a call
    * runs is not in the bytecode, so the combinators are a list: any other call (`map` then `flatMap`, `recoverWith` after
    * a success path that may fail) may run each lambda it is handed, and two calls of one combinator run one lambda each.
    */
  object Alternatives {

    /** A lambda's place among the alternatives of one call: the call's offset in the building body, its index by order. */
    final case class Arm(call: Int, index: Int)

    /** The combinators (`owner#name`, as a call is named) running at most one of the functions they are handed. */
    private val Combinators: Set[String] = Set(
      "scala.util.Either#fold",
      "scala.util.Left#fold",
      "scala.util.Right#fold",
      "scala.Option#fold",
      "scala.Some#fold",
      "scala.None$#fold",
      "scala.util.Try#fold",
      "scala.util.Success#fold",
      "scala.util.Failure#fold",
      "scala.concurrent.Future#transform"
    )

    def of(indys: Seq[(Int, String, Int)], calls: Seq[(String, Int, String)], bodies: Map[Int, String]): Map[String, Arm] =
      HandedTo
        .handed(indys, calls, bodies, HandedTo.anyScalaFunction)
        .filter { case (_, _, (callee, _)) => Combinators(callee) }
        .groupBy { case (_, _, (_, call)) => call }
        .collect { case (call, lambdas) if lambdas.map(_._1).distinct.size >= 2 => call -> lambdas.sortBy(_._2).map(_._1).distinct }
        .flatMap { case (call, lambdas) => lambdas.zipWithIndex.map { case (lambda, index) => lambda -> Arm(call, index) } }
  }

  /** The branches a method body takes on one source line (each conditional jump, each switch once), as its
    * LineNumberTable places them. A macro's expansion sits on the line of the call that expands it.
    */
  final case class LineBranches(line: Int, branches: Int)

  /** The classes a class file uses, and its shape: [[ClassFileReader]] reads it. */
  def read(bytes: Array[Byte]): Compiled = ClassFileReader.read(bytes)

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

    /** Each invoke's offset -> its operands' text, for the instruction offsets `starts` of `code`. */
    def of(
        code: Array[Byte],
        starts: Seq[Int],
        constant: Int => String,
        invoked: Int => (String, String),
        field: Int => String,
        local: (Int, Int) => Option[String]): Map[Int, String] =
      new OperandReader(code, starts.toIndexedSeq, OperandReader.Sources(constant, invoked, field, local)).invokes
  }

  /** The classes a descriptor or a generic signature names (internal names, `a/b/C`; an inner class of a generic outer,
    * `La/Outer<TT;>.Inner;`, as `a/Outer$Inner`). Type variables, primitives and wildcards name none.
    */
  object Signatures {
    def types(s: String): Seq[String] = new SignatureReader(s).types
  }
}
