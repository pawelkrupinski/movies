package services.identity.agreement

import services.identity.ModelResolution
import models.{KinoMuza, KinoPalacowe, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, StoredFamily}
import services.identity.measures.{Listing, ResolverDecision}
import models.ListingKey

import scala.collection.mutable
import tools.ThePoint.thePoint

/** The agreement stage's cluster keys ([[ClusterKeys]]): a decision handed over again keeps its key, a new one takes the
 *  key of the cluster gone it overlaps (a merge naming the key it absorbed) or a fresh one, a restart re-attaches the
 *  stored keys by first listing and resumes the counter past them, and a published apply's keys stay readable beside
 *  the next's. */
class ClusterKeysSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val Seq(muza, multikino, palacowe) = Seq(KinoMuza, Multikino, KinoPalacowe).map(listing(_, "Klondike", year = Some(2022))).sortBy(_.key)(using ListingKey.ordering)

  private def cluster(listings: Listing*) = ResolverDecision(listings.map(_.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)()

  /** One apply's keying: what [[ClusterKeys.assign]] gave each decision, and the merges it named, published. */
  private def applied(keys: ClusterKeys, first: Boolean, decisions: ResolverDecision*): (Seq[String], Seq[(String, String)]) = {
    val assigned = new java.util.IdentityHashMap[ResolverDecision, String]()
    val merged   = mutable.ArrayBuffer.empty[(String, String)]
    keys.assign(ModelResolution.of(decisions*), if (first) AgreementStage.Apply.First else AgreementStage.Apply.Later, assigned, merged)
    keys.publish(assigned)
    (decisions.map(assigned.get), merged.toSeq)
  }

  "A decision handed over again" should "keep its key, a new one take a fresh key, and one never handed be keyed by its first listing" in {
    val keys = new ClusterKeys(new InMemoryAgreementKeys)
    val (one, two) = (cluster(muza), cluster(multikino, palacowe))
    applied(keys, first = true, one, two)._1 shouldBe Seq("0", "1")
    val three = cluster(muza)
    thePoint {
      applied(keys, first = false, one, two)._1 shouldBe Seq("0", "1")
      keys.keyOf(three) shouldBe StoredFamily.idOf(three.members).value
    }
  }

  "A merge" should "keep the older key of the clusters it joins, and name the key it absorbed" in {
    val keys = new ClusterKeys(new InMemoryAgreementKeys)
    val (one, two) = (cluster(muza), cluster(multikino, palacowe))
    applied(keys, first = true, one, two)
    val (merged, absorbed) = applied(keys, first = false, cluster(muza, multikino, palacowe))
    thePoint {
      merged shouldBe Seq("0")
      absorbed shouldBe Seq("0" -> "1")
    }
  }

  "A restart" should "re-attach each stored key by its cluster's first listing, and hand out no key it stored again" in {
    val store = new InMemoryAgreementKeys
    val before = new ClusterKeys(store)
    applied(before, first = true, cluster(muza), cluster(multikino), cluster(palacowe))
    store.all().next shouldBe 3L
    val after = new ClusterKeys(store)
    // Pałacowe's cluster first now, Multikino's gone: Pałacowe keeps 2, Muza 0, and a new cluster takes 3, never the retired 1
    val (named, _) = applied(after, first = true, cluster(palacowe), cluster(muza), cluster(listing(KinoMuza, "Dune", year = Some(2021))))
    thePoint {
      named shouldBe Seq("2", "0", "3")
      store.all().keys.map(_.key).toSet shouldBe Set(0L, 2L, 3L)
    }
  }

  it should "hand out no stored key again when a write stored keys but not the counter past them" in {
    val store = new InMemoryAgreementKeys
    // the moved keys written, the counter's write lost: 0 and 1 stored, the counter still at 1
    store.replace(Set.empty, Seq(StoredKey(0, StoredFamily.idOf(Seq(muza.key)).value), StoredKey(1, StoredFamily.idOf(Seq(multikino.key)).value)), 1L)
    val (named, _) = applied(new ClusterKeys(store), first = true, cluster(muza), cluster(multikino), cluster(palacowe))
    thePoint {
      named shouldBe Seq("0", "1", "2")
    }
  }

  "The last apply's keys" should "stay readable once the next apply published its own" in {
    val keys = new ClusterKeys(new InMemoryAgreementKeys)
    val one  = cluster(muza)
    applied(keys, first = true, one)
    val two  = cluster(muza, multikino)   // the model reshaped the cluster: a new decision object, the key carried by overlap
    thePoint {
      applied(keys, first = false, two)
      (keys.keyOf(one), keys.keyOf(two)) shouldBe (("0", "0"))
      applied(keys, first = false, two)
      keys.keyOf(one) shouldBe StoredFamily.idOf(one.members).value
    }
  }

  "The keying decision" should "name what it stores as a value: nothing for a decision handed over again, the moved keys for a new one" in {
    val one    = cluster(muza)
    val before = new java.util.IdentityHashMap[ResolverDecision, String]()
    before.put(one, "0")
    val again  = ClusterKeys.keying(ModelResolution.of(one), before, _ => false, Map(0L -> one), Map(0L -> StoredFamily.idOf(one.members).value), 1L, None)
    again.kept shouldBe Seq(one -> "0")
    again.rekeying shouldBe None
    val two    = cluster(multikino)
    val more   = ClusterKeys.keying(ModelResolution.of(one, two), before, _ => false, Map(0L -> one), Map(0L -> StoredFamily.idOf(one.members).value), 1L, None)
    thePoint {
      more.rekeying.map(_.keyed) shouldBe Some(Seq(two -> 1L))
      more.rekeying.flatMap(_.write) shouldBe Some(ClusterKeys.KeyWrite(Set.empty, Seq(StoredKey(1L, StoredFamily.idOf(two.members).value)), 2L))
    }
  }

  it should "re-attach a stored key by first listing on the first apply, and move the counter past every stored key" in {
    val held   = AgreementKeys.Held(Seq(StoredKey(4, StoredFamily.idOf(Seq(palacowe.key)).value), StoredKey(7, StoredFamily.idOf(Seq(muza.key)).value)), 2L)
    val one    = cluster(palacowe)
    val keying = ClusterKeys.keying(ModelResolution.of(one), new java.util.IdentityHashMap, _ => false, Map.empty, Map.empty, 0L, Some(held))
    keying.counter shouldBe 8L
    val rekeyed = keying.rekeying.get
    thePoint {
      rekeyed.keyed shouldBe Seq(one -> 4L)
      rekeyed.retired shouldBe Set(7L)
      rekeyed.moved shouldBe empty
      rekeyed.firsts shouldBe Some(held.keys.map(k => k.key -> k.first).toMap)
      rekeyed.write shouldBe Some(ClusterKeys.KeyWrite(Set(7L), Nil, 8L))
    }
  }
}
