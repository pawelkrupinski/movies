package ratchets.quality

import ratchets.config.{Knowledge, MeasureRules}
import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** PARTIAL OR UNSAFE CALLS (ported from the earlier tool's `partialCalls` 2026-12-10, corrected for a typed codebase): per source,
  * `.get` with no argument list (Option's), `.head`, `.last`, `.tail`, `.reduce` (and `reduceLeft` / `reduceRight`),
  * `asInstanceOf`, `isInstanceOf` and the `null` literal. Text-level: a collection proven non-empty still counts.
  *
  * What is NOT `.get` of an Option (each with a counted twin in PartialCallsTest):
  *   - a Tapir endpoint's `endpoint.get` / `adminEndpoint.get` / `groups.get` (a name ending `Endpoint`, `endpoint`, or
  *     a val or def of this source built from one), an sttp `basicRequest.get`, and a quicklens path (`.each.get`, and
  *     so `.each.head`: OpenAPI's operations of a path);
  *   - a lookup handed on as a function: an argument of `map`, `traverse`, ... (`ids.traverse(repo.get)`), or the
  *     default of a parameter of a function type (`lookup: String => Option[String] = sys.env.get`);
  *   - a lookup passed on eta-expanded (`new Cache(store.get)`) looks the same as an Option's `get` to a source
  *     reader; QualityReport drops each `.get` row the compiled code does not confirm as a partial holder's ([[PartialGets]]).
  *   - a total `get`: a Java atomic's, a supplier's, a future's (names this source declares with such a type, or the
  *     answer of `submit` / `schedule`).
  *
  * What is NOT a `null` the rule counts, because the rule that passing `null` into a Java API is fine allows it. Syntax cannot tell a Java API from ours, so it reads what the repository declares: a callee or
  * operand whose name no Scala source of this repository declares as a member (a def, val, class, object, field), or
  * one this source imports from a package outside the repository's root package (a `root-package` row of its measure rules), is external:
  *   - `null` as an argument of a call, `new` or `extends` of an external callee (`new AtomicReference(null)`,
  *     `service.getWallet(null: String)`, `Transaction.createEthCallTransaction(null, ...)`);
  *   - `null` compared (`==`, `!=`, `eq`, `ne`) with an external operand: a call or a name of such, or a local name
  *     (`e.getMessage != null`, `map.put(k, v) == null`; a LOCAL Scala variable compared with null goes unseen: no
  *     types are read);
  *   - `null` in an `override def` of a class whose every supertype is external (a callback or provider interface).
  *     Still counted: a `null` default (`amount: BigDecimal = null`), a `null` stored in a val or var, a `null`
  *     returned from our own method, a `null` handed to a callee the repository declares, and a `null` compared with a
  *     member the repository declares.
  */
object PartialCalls {

  private val Partial = Set("head", "last", "tail", "asInstanceOf", "isInstanceOf")
  private val Reductions = Set("reduce", "reduceLeft", "reduceRight")

  /** The holders whose `.get` reads a value that is always there (a Java atomic, a supplier, a thread's future): the
    * type or constructor a name is declared with starts with one of these.
    */
  private val TotalGetHolders =
    Seq("Atomic", "Supplier", "ThreadLocal", "CompletableFuture", "Future", "DynamicVariable")

  /** The calls whose answer is a Java future, `.get` its blocking (total) wait. */
  private val FutureCalls = Set("submit", "schedule", "supplyAsync", "invokeAny")

  /** The higher-order calls a lookup's `get` is handed to as a function (`ids.flatMap(byId.get)`). */
  private val HigherOrder = Set(
    "map",
    "flatMap",
    "foreach",
    "filter",
    "filterNot",
    "exists",
    "forall",
    "collect",
    "count",
    "find",
    "partition",
    "groupBy",
    "sortBy",
    "takeWhile",
    "dropWhile",
    "flatten",
    "andThen",
    "compose",
    "orElse",
    "fold",
    "traverse",
    "flatTraverse",
    "traverse_"
  )

  private val NullComparisons = Set("==", "!=", "eq", "ne")

  /** Library types that are Scala's own: a value of one is no Java API's answer. */
  private val ScalaTypes =
    Set("Option", "Some", "Seq", "List", "Vector", "Set", "Map", "Either", "Left", "Right", "Array")

  /** The member names the sources declare (a def, val, var, type, class, object or constructor field outside a method
    * body): what tells a callee of ours from a Java API's.
    */
  def declaredNames(trees: Seq[Tree]): Set[String] = trees.flatMap(declaredIn).toSet

  private def declaredIn(tree: Tree): Seq[String] = {
    val names = Seq.newBuilder[String]
    def visit(t: Tree, local: Boolean): Unit = {
      if (!local) names ++= declaredBy(t)
      t match {
        case c: Defn.Class => c.ctor.paramClauses.flatMap(_.values).foreach(p => names += p.name.value)
        case _             => ()
      }
      t match {
        case tpl: Template => tpl.children.foreach(visit(_, local = false))
        case _             => t.children.foreach(visit(_, local = local || t.is[Term] || t.is[Defn]))
      }
    }
    visit(tree, local = false)
    names.result()
  }

  /** The names a member declaration introduces (a val's or var's patterns' variables); none for anything else. */
  private def declaredBy(t: Tree): Seq[String] = t match {
    case d: (Defn.Def | Decl.Def | Defn.Class | Defn.Trait | Defn.Object | Defn.Type | Defn.EnumCase) =>
      Seq(d.name.value)
    case v: (Defn.Val | Defn.Var | Decl.Val) => v.pats.flatMap(_.collect { case p: Pat.Var => p.name.value })
    case _                                   => Nil
  }

  /** Every partial or unsafe call of a source, in source order. `declared` is the repository's [[declaredNames]]. */
  def of(tree: Tree, declared: Set[String], rules: MeasureRules): Seq[Safety.Finding] =
    new Reader(tree, declared, rules).findings

  final private class Reader(tree: Tree, declared: Set[String], rules: MeasureRules) {
    private val rootPackage = rules.root
    private val knowledge = rules.knowledge
    private val holders = totalGetHolders
    private val externalImports = importedFromOutside
    private val endpointNames = endpointValues

    def findings: Seq[Safety.Finding] = {
      val found = Seq.newBuilder[Safety.Finding]
      def visit(t: Tree): Unit = {
        t match {
          case s @ Term.Select(receiver, Term.Name("get")) if optionGet(s, receiver) => found += finding(s, ".get")
          case s @ Term.Select(receiver, Term.Name(name)) if partialSelect(name, receiver) =>
            found += finding(s, s".$name")
          case n: Lit.Null if !allowedNull(n) => found += finding(n, "null")
          case _                              => ()
        }
        t.children.foreach(visit)
      }
      visit(tree)
      found.result().sortBy(_.line)
    }

    private def optionGet(s: Term.Select, receiver: Term): Boolean = !applied(s) && !notOptionGet(s, receiver)

    private def partialSelect(name: String, receiver: Term): Boolean =
      (Partial(name) || Reductions(name)) && !(name == "head" && quicklensPath(receiver))

    private def finding(t: Tree, what: String) = Safety.Finding(t.pos.startLine + 1, what)

    // `.get`

    private def notOptionGet(s: Term.Select, receiver: Term): Boolean =
      total(receiver) || builder(receiver) || lookupFunction(s) || quicklensPath(receiver)

    private def total(receiver: Term): Boolean = receiver match {
      case Term.Name(name)                                            => holders(name)
      case Term.Select(_, Term.Name(name))                            => holders(name)
      case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(call)), _) => FutureCalls(call)
      case _                                                          => false
    }

    private def builder(receiver: Term): Boolean =
      spine(receiver, knowledge.endpoints).exists(name => knowledge.endpoints.matches(name) || endpointNames(name) || knowledge.requestBuilders(name))

    private def quicklensPath(receiver: Term): Boolean = receiver match {
      case Term.Select(outer, Term.Name(field)) => field == "each" || quicklensPath(outer)
      case _                                    => false
    }

    /** Whether a `.get` is a lookup function handed on, not a read: an argument of a higher-order call, or the default
      * of a parameter whose type is a function.
      */
    private def lookupFunction(s: Term.Select): Boolean = s.parent.exists {
      case args: Term.ArgClause =>
        args.parent.exists {
          case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(call)), _) => (HigherOrder(call) || knowledge.higherOrder(call))
          case Term.ApplyInfix.After_4_6_0(_, Term.Name(op), _, _)        => (HigherOrder(op) || knowledge.higherOrder(op))
          case _                                                          => false
        }
      case p: Term.Param => p.decltpe.exists(t => t.is[Type.Function] || t.is[Type.ContextFunction])
      case _             => false
    }

    /** Whether a selection is the function of an application (`x.get()`, `m.get(key)`): a call with an argument list.
      */
    private def applied(s: Term.Select): Boolean = s.parent.exists {
      case a: Term.Apply     => a.fun eq s
      case t: Term.ApplyType =>
        t.parent.exists { case a: Term.Apply => a.fun eq t; case _ => false } // `doc.get[BsonString]("host")`
      case _ => false
    }

    /** The names a source declares (a val, var or parameter) with a type or constructor of a [[TotalGetHolders]]
      * holder.
      */
    private def totalGetHolders: Set[String] =
      tree
        .collect {
          case v: Defn.Val => if (v.decltpe.exists(holder) || holder(v.rhs)) names(v.pats) else Nil
          case v: Defn.Var => if (v.decltpe.exists(holder) || holder(v.body)) names(v.pats) else Nil
          case p: Term.Param if p.decltpe.exists(holder) => Seq(p.name.value)
        }
        .flatten
        .toSet

    private def names(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }

    /** Whether a type, or the expression building a value, is one of a [[TotalGetHolders]] holder. */
    private def holder(t: Tree): Boolean = {
      val head = t match {
        case Term.New(init)                 => init.tpe.syntax
        case Term.Apply.After_4_6_0(fun, _) => fun.syntax
        case other                          => other.syntax
      }
      val simple = head.takeWhile(_ != '[').split('.').lastOption.getOrElse("")
      (TotalGetHolders ++ rules.totalGetHolders).exists(simple.startsWith)
    }

    /** The vals and defs of this source built from a Tapir endpoint (`val base = adminEndpoint.in("x")`), to a
      * fixpoint.
      */
    private def endpointValues: Set[String] = {
      val bindings: Seq[(Seq[String], Tree)] = tree.collect {
        case v: Defn.Val => (v.pats.flatMap(_.collect { case p: Pat.Var => p.name.value }), v.rhs)
        case d: Defn.Def => (Seq(d.name.value), d.body)
      }
      val endpointParams = tree.collect {
        case p: Term.Param if p.decltpe.flatMap(typeName).exists(knowledge.endpoints.matches) => p.name.value
      }.toSet
      @scala.annotation.tailrec
      def grow(known: Set[String]): Set[String] = {
        val next = bindings
          .filter((_, rhs) => spine(rhs, knowledge.endpoints).exists(name => knowledge.endpoints.matches(name) || known(name)))
          .flatMap(_._1)
          .toSet
        if (next.subsetOf(known)) known else grow(known ++ next)
      }
      grow(endpointParams)
    }

    // `null`

    private def importedFromOutside: Set[String] = tree
      .collect {
        case i: Importer if !i.ref.syntax.startsWith(rootPackage) =>
          i.importees.collect {
            case Importee.Name(name)      => name.value
            case Importee.Rename(_, name) => name.value
          }
      }
      .flatten
      .toSet

    private def external(name: String): Boolean = externalImports(name) || !declared(name)

    private def allowedNull(n: Lit.Null): Boolean =
      handedToExternal(n) || comparedWithExternal(n) || returnedByExternalOverride(n)

    /** `null` as an argument (possibly named or ascribed) of a call, `new` or `extends` of an external callee. */
    private def handedToExternal(n: Lit.Null): Boolean = {
      def argument(t: Tree): Option[Tree] = t.parent.flatMap {
        case wrapper @ (_: Term.Ascribe | _: Term.Assign) => argument(wrapper)
        case clause: Term.ArgClause           => clause.parent
        case _                                => None
      }
      argument(n).exists {
        case Term.Apply.After_4_6_0(fun, _) => externalOperand(fun, 0)
        case init: Init                     => typeName(init.tpe).exists(external)
        case _                              => false
      }
    }

    private def comparedWithExternal(n: Lit.Null): Boolean = {
      val infix = n.parent.flatMap {
        case clause: Term.ArgClause => clause.parent
        case other                  => Some(other)
      }
      infix.exists {
        case Term.ApplyInfix.After_4_6_0(lhs, Term.Name(op), _, args) if NullComparisons(op) =>
          val other = if (lhs eq n) args.values.headOption else Some(lhs)
          other.exists(externalOperand(_, 0))
        case _ => false
      }
    }

    private val MaxResolution = 4

    /** Whether a value, or the function called, comes from a Java API or other library: a name whose binding in scope
      * (parameter, val, pattern variable, class member) has an external type or an external right-hand side, or a name
      * no source of the repository declares; a selection on such a value, or of a name nobody declares; a call of
      * either. `depth` bounds the walk through right-hand sides.
      */
    private def externalOperand(t: Tree, depth: Int): Boolean = t match {
      case name: Term.Name                         => depth < MaxResolution && external(name, depth)
      case Term.Select(qualifier, Term.Name(name)) =>
        !declared(name) || externalImports(name) || externalOperand(qualifier, depth + 1)
      case Term.Apply.After_4_6_0(fun, _) => externalOperand(fun, depth)
      case a: Term.ApplyType              => externalOperand(a.fun, depth)
      case Term.Ascribe(expr, _)          => externalOperand(expr, depth)
      case Term.New(init)                 => typeName(init.tpe).exists(external)
      case _                              => false
    }

    private def external(name: Term.Name, depth: Int): Boolean = binding(name) match {
      case Some(Left(tpe))  => typeName(tpe).exists(t => externalType(t, qualified = qualifiedType(tpe)))
      case Some(Right(rhs)) => externalOperand(rhs, depth + 1)
      case None             => externalType(name.value, qualified = false)
    }

    /** Whether a type or constructor name is external; Scala's own collections and Option never are, unless imported.
      */
    private def externalType(name: String, qualified: Boolean): Boolean =
      external(name) && (qualified || externalImports(name) || !ScalaTypes(name))

    /** The nearest binding of a name: its declared type, else its right-hand side. */
    private def binding(name: Term.Name): Option[Either[Type, Term]] = scan(name.value, name)

    private def scan(name: String, from: Tree): Option[Either[Type, Term]] = from.parent.flatMap { parent =>
      val found: Option[Either[Type, Term]] = parent match {
        case d: Defn.Def      => params(name, d.paramClauses.flatMap(_.values))
        case f: Term.Function => params(name, f.paramClause.values)
        case c: Defn.Class    => params(name, c.ctor.paramClauses.flatMap(_.values))
        case c: Case          => typed(name, c.pat).orElse(bound(name, Seq(c.pat), None, None))
        case b: Term.Block    => siblings(name, b.stats, from)
        case t: Template      => siblings(name, t.body.stats, from)
        case _                => None
      }
      found.orElse(scan(name, parent))
    }

    private def bound(
        name: String,
        patterns: Seq[Pat],
        declaredType: Option[Type],
        rhs: Option[Term]): Option[Either[Type, Term]] =
      if (patterns.exists(_.collect { case v: Pat.Var if v.name.value == name => () }.nonEmpty))
        declaredType.map(Left(_)).orElse(rhs.map(Right(_)))
      else None

    private def typed(name: String, pat: Pat): Option[Either[Type, Term]] = pat.collect {
      case Pat.Typed(v: Pat.Var, tpe) if v.name.value == name => Left(tpe)
    }.headOption

    private def params(name: String, ps: Seq[Term.Param]): Option[Either[Type, Term]] =
      ps.find(_.name.value == name).flatMap(_.decltpe).map(Left(_))

    private def siblings(name: String, stats: Seq[Stat], from: Tree): Option[Either[Type, Term]] =
      stats.collectFirst(Function.unlift {
        case v: Defn.Val if v ne from => bound(name, v.pats, v.decltpe, Some(v.rhs))
        case v: Defn.Var if v ne from => bound(name, v.pats, v.decltpe, Some(v.body))
        case _                        => None
      })

    /** `null` in an `override def` of a class whose every supertype is external. */
    private def returnedByExternalOverride(n: Lit.Null): Boolean = {
      def enclosing[T <: Tree](t: Tree)(matches: PartialFunction[Tree, T]): Option[T] =
        t.parent.flatMap(p => matches.lift(p).orElse(enclosing(p)(matches)))
      enclosing(n) { case d: Defn.Def if d.mods.exists(_.is[Mod.Override]) => d }.exists { d =>
        enclosing(d) { case t: Template => t }.exists { template =>
          template.inits.nonEmpty && template.inits.forall(init => typeName(init.tpe).exists(external))
        }
      }
    }

    private def qualifiedType(t: Type): Boolean = t match {
      case _: Type.Select                   => true
      case Type.Apply.After_4_6_0(inner, _) => qualifiedType(inner)
      case _                                => false
    }

    private def typeName(t: Type): Option[String] = t match {
      case Type.Name(name)                  => Some(name)
      case Type.Select(_, name)             => Some(name.value)
      case Type.Apply.After_4_6_0(inner, _) => typeName(inner)
      case _                                => None
    }
  }

  /** The names along a call chain's receivers: `a.b(c).d` is d, b, a (arguments aside). */
  private def spine(t: Tree, endpoints: Knowledge.EndpointNames): List[String] = t match {
    case Term.Name(name)                         => List(name)
    case Term.Select(qualifier, Term.Name(name)) =>
      val names = spine(qualifier, endpoints)
      // `config.endpoint` is a field: an endpoint name selected from a qualifier counts only when it is a qualifier's
      if (endpoints.names(name) && !names.exists(endpoints.qualifiers)) names else name :: names
    case Term.Apply.After_4_6_0(fun, _) => spine(fun, endpoints)
    case a: Term.ApplyType              => spine(a.fun, endpoints)
    case _                              => Nil
  }

}
