package tools.persistence

import java.util.Objects

import scala.compiletime.{asMatchable, erasedValue, summonInline}
import scala.concurrent.Await
import scala.reflect.ClassTag
import scala.util.{Failure, Success, Try}

import org.bson.codecs.configuration.CodecRegistry
import org.bson.codecs.{DecoderContext, EncoderContext}
import org.bson.{BsonDocument, BsonDocumentReader, BsonDocumentWriter}
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoDatabase, SingleObservableFuture}
import tools.SpecTimeouts
import tools.{IntegrationMongoTarget, IsolatedMongoDatabase}

/**
 * Writes a [[FullyPopulated]] value of every type in a [[tools.PersistedCodecs]] list
 * to a real Mongo through the real codec, reads it back, and reports every way the
 * value that came back differs from the one written.
 *
 * `dropped` names the fields a codec deliberately does not persist, as
 * `"<SimpleClassName>.<field>"` — a cache-only field, say. Anything else that fails to
 * encode, fails to decode, or comes back different is a finding.
 */
object PersistedRoundTrip {

  /** Round-trip BOTH of a registry's lists ([[tools.PersistedCodecs.OmittingNone]] and
   *  `WritingNone`) in a throwaway database of their own, dropped afterwards. Returns the
   *  types covered and the findings. */
  inline def registry[OmittingNone <: Tuple, WritingNone <: Tuple](target: IntegrationMongoTarget, registry: CodecRegistry, dropped: Set[String]): (List[String], Seq[String]) =
    val findings = IsolatedMongoDatabase.withDatabase(target, "persisted-codecs") { database =>
      all[OmittingNone](registry, database, dropped) ++ all[WritingNone](registry, database, dropped)
    }
    (names[OmittingNone] ++ names[WritingNone], findings)

  /** One finding per type that did not survive, empty when every type did. */
  inline def all[T <: Tuple](registry: CodecRegistry, database: MongoDatabase, dropped: Set[String]): Seq[String] =
    inline erasedValue[T] match {
      case _: EmptyTuple => Nil
      case _: (head *: tail) =>
        one[head](FullyPopulated.of[head](using summonInline[FullyPopulated[head]]), registry, database, dropped)(
          using summonInline[ClassTag[head]]) ++ all[tail](registry, database, dropped)
    }

  /** The simple names of every type in `T` — so a spec can say which it covered. */
  inline def names[T <: Tuple]: List[String] = inline erasedValue[T] match {
    case _: EmptyTuple      => Nil
    case _: (head *: tail) => summonInline[ClassTag[head]].runtimeClass.getSimpleName :: names[tail]
  }

  def one[T](value: T, registry: CodecRegistry, database: MongoDatabase, dropped: Set[String])(using tag: ClassTag[T]): Seq[String] = {
    val cls  = tag.runtimeClass.asInstanceOf[Class[T]]
    val name = cls.getSimpleName
    val attempt = for
      codec   <- Try(registry.get(cls))
      encoded <- Try { val document = new BsonDocument(); codec.encode(new BsonDocumentWriter(document), value, EncoderContext.builder().build()); document }
      stored  <- Try(store(database, name, encoded))
      decoded <- Try(codec.decode(new BsonDocumentReader(stored), DecoderContext.builder().build()))
    yield decoded
    attempt match {
      case Failure(e)    => Seq(s"$name: ${e.getClass.getSimpleName}: ${e.getMessage}")
      case Success(back) => differences(value, back, name, dropped).map(d => s"$name: $d")
    }
  }

  /** Insert, then read the document back by its `_id` — Mongo supplies an ObjectId when the
   *  type carries none, and the decoder skips it as it skips any unknown field. */
  private def store(database: MongoDatabase, name: String, document: BsonDocument): BsonDocument = {
    val collection = database.getCollection[BsonDocument](s"roundtrip_$name")
    val _ = Await.result(collection.insertOne(document).toFuture(), SpecTimeouts.Io)
    Await.result(collection.find(Filters.eq("_id", document.get("_id"))).head(), SpecTimeouts.Io)
  }

  /** Where `actual` departs from `expected`, as `path: expected → actual` lines. Walks
   *  case classes field by field, so a finding names the field rather than dumping two
   *  whole records. */
  // A reflective walk over decoded values of any type: its comparisons are the universal equality (Objects.equals).
  def differences(expected: Any, actual: Any, path: String, dropped: Set[String]): Seq[String] =
    (expected.asMatchable, actual.asMatchable) match {
      case (e: collection.Map[?, ?], a: collection.Map[?, ?]) =>
        val (em, am) = (e.asInstanceOf[collection.Map[Any, Any]], a.asInstanceOf[collection.Map[Any, Any]])
        if !Objects.equals(em.keySet, am.keySet) then Seq(s"$path: keys ${em.keySet} → ${am.keySet}")
        else em.keys.toSeq.flatMap(k => differences(em(k), am(k), s"$path[$k]", dropped))
      case (e: collection.Set[?], a: collection.Set[?]) =>
        if Objects.equals(e, a) then Nil else Seq(s"$path: $e → $a")
      case (e: Iterable[?], a: Iterable[?]) =>
        if e.size != a.size then Seq(s"$path: ${e.size} element(s) → ${a.size}")
        else e.zip(a).zipWithIndex.toSeq.flatMap { case ((ev, av), i) => differences(ev, av, s"$path[$i]", dropped) }
      case (e: Array[?], a: Array[?]) =>
        differences(e.toSeq, a.toSeq, path, dropped)
      // after the collections: a `::` is a Product too, walked as the collection it is
      case (e: Product, a: Product) if Objects.equals(e.getClass, a.getClass) && e.productArity > 0 =>
        val owner = e.getClass.getSimpleName
        e.productElementNames.zip(e.productIterator.zip(a.productIterator)).toSeq.flatMap {
          case (field, _) if dropped(s"$owner.$field") => Nil
          case (field, (ev, av))                       => differences(ev, av, s"$path.$field", dropped)
        }
      case (e, a) if Objects.equals(e, a) => Nil
      case (e, a)           => Seq(s"$path: $e → $a")
    }
}
