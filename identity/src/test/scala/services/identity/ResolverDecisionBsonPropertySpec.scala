package services.identity

import models.ListingKey
import org.bson.{BsonDocument, BsonInt32, BsonString}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.identity.CodecGenerators.{genDecision, genKey, genQuestion, genText}
import services.identity.measures.{DecisionTrace, ResolverDecision}
import services.identity.vocabulary.ListingKeyBson

/** A stored decision, as rules over drawn decisions: every field reads back as written -- from the document and from the
 *  bytes the driver writes --, an absent optional field stays absent, the trace a no-match keeps reads back by the
 *  members' place, members stored in buckets read back sorted, an integer stored for a number reads as that number, a
 *  field it does not know is skipped, and a required field missing is refused by name. Texts vary over accents, CJK,
 *  emoji, a no-break space, a bar and a quote; numbers over zero, one and the Int range; every optional field is drawn
 *  present and absent; every kind of awaited question and every basis is drawn. */
class ResolverDecisionBsonPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private def viaDriverBytes(d: BsonDocument): BsonDocument = new org.bson.RawBsonDocument(d, new org.bson.codecs.BsonDocumentCodec()).toBsonDocument

  "a stored decision" should "read back with every field, from the document and from the bytes the driver writes" in {
    forSeeded(genDecision) { decision =>
      val written = ResolverDecisionBson.encode(decision)
      ResolverDecisionBson.decode(written) shouldBe decision
      ResolverDecisionBson.decode(viaDriverBytes(written)) shouldBe decision
    }
  }

  it should "read back the trace the model keeps of it, by the members' place among them sorted" in {
    forSeeded(genDecision) { decision =>
      ResolverDecisionBson.decode(ResolverDecisionBson.encode(decision)).trace shouldBe DecisionTrace.kept(decision)
    }
  }

  it should "write a field only when it holds something: a null for a missing film, fallback, leaning and candidate, no filmTitled when none" in {
    forSeeded(genDecision) { decision =>
      val d = ResolverDecisionBson.encode(decision)
      d.get("film").isNull shouldBe decision.film.isEmpty
      d.get("fallback").isNull shouldBe decision.fallback.isEmpty
      d.get("leaning").isNull shouldBe decision.leaning.isEmpty
      d.get("candidate").isNull shouldBe decision.candidate.isEmpty
      d.containsKey("filmTitled") shouldBe decision.filmTitled.nonEmpty
      decision.fallback.foreach { taken =>
        d.getDocument("fallback").containsKey("title") shouldBe taken.title.isDefined
        d.getDocument("fallback").containsKey("year") shouldBe taken.year.isDefined
      }
      d.getArray("explanation").size shouldBe decision.explanation.size
      d.getArray("contradictions").size shouldBe decision.contradictions.size
      d.getDocument("agreed").size shouldBe decision.agreed.size
    }
  }

  it should "read back its members sorted when they are stored in buckets, whatever order they were drawn in" in {
    forSeeded(Gen.zip(genDecision, Gen.choose(33, 70).flatMap(Gen.listOfN(_, genKey)))) { case (decision, many) =>
      val sorted  = many.sorted(using ListingKey.ordering)
      val stored  = ResolverDecisionBson.encodeWith(decision.copy(members = sorted)(decision.trace), keys =>
        MongoIdentityModelStore.bucketed(keys)(identity, ListingKeyBson.encode))
      stored.getArray("members").getValues.get(0).isArray shouldBe true
      ResolverDecisionBson.decode(stored).members shouldBe sorted
    }
  }

  it should "read a whole-number confidence and probability stored as an integer, as the number" in {
    forSeeded(Gen.zip(genDecision, Gen.choose(0, 1))) { case (decision, whole) =>
      val stored = ResolverDecisionBson.encode(decision.copy(confidence = whole.toDouble, fallback = decision.fallback.map(_.copy(probability = whole.toDouble)))(decision.trace))
      stored.put("confidence", new BsonInt32(whole))
      Option(stored.get("fallback")).filter(_.isDocument).foreach(_.asDocument.put("probability", new BsonInt32(whole)))
      ResolverDecisionBson.decode(stored).confidence shouldBe whole.toDouble
      ResolverDecisionBson.decode(stored).fallback.map(_.probability) shouldBe decision.fallback.map(_ => whole.toDouble)
    }
  }

  it should "skip a field it does not know, at the top and in a fallback, a leaning and a candidate" in {
    forSeeded(Gen.zip(genDecision, genText)) { case (decision, extra) =>
      val stored = ResolverDecisionBson.encode(decision)
      stored.put("surplus", new BsonString(extra))
      Seq("fallback", "leaning", "candidate").foreach(name => Option(stored.get(name)).filter(_.isDocument).foreach(_.asDocument.put("surplus", new BsonInt32(1))))
      ResolverDecisionBson.decode(stored) shouldBe decision
    }
  }

  it should "refuse a document without its members, confidence or basis, naming the field" in {
    forSeeded(genDecision) { decision =>
      Seq("members", "confidence", "basis").foreach { field =>
        val broken = ResolverDecisionBson.encode(decision); broken.remove(field)
        intercept[Exception](ResolverDecisionBson.decode(broken)).getMessage should include(field)
      }
    }
  }

  "an awaited question's stored id" should "name the question it was made of, whatever its text" in {
    forSeeded(genQuestion) { question =>
      ResolverDecisionBson.awaitedId(question).flatMap(ResolverDecisionBson.awaitedOf) shouldBe Some(question)
    }
  }
}
