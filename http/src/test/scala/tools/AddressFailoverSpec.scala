package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.InetAddress
import tools.AddressFailoverCases.{both, dead, live, policy, t0}
import ratchets.testsupport.ThePoint.thePoint

/** ES "Ocine Gavarres" (tickets.ocinegavarres.es, 2026-11-10..15): two addresses, one dropping every connection, and the
 *  JDK's client tried only the first — 10 h of failed scrapes at a time while the other answered. A host's addresses are
 *  handed out reachable first, and a request whose connect fails goes again to the next (end to end, in a JVM of its
 *  own: AddressFailoverIntegrationSpec). */
class AddressFailoverSpec extends AnyFlatSpec with Matchers {
  "lookup" should "hand a host's addresses out in the resolver's order until one fails to connect, then behind the others" in {
    val clock    = new MutableClock(t0)
    val failover = new AddressFailover(clock, FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
    failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe true
    failover.lookup("Tickets.Ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
    clock.setTo(t0.plus(AddressFailover.Remember).plusSeconds(1))
    thePoint {
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
    }
  }

  it should "keep a lookup for its cache time, and ask the resolver again after" in {
    val clock    = new MutableClock(t0)
    val failover = new AddressFailover(clock, FailoverMode.Active)
    var asked    = 0
    val counting = (_: String) => { asked += 1; Seq(dead, live) }
    failover.lookup("a.example", policy, counting)
    failover.lookup("a.example", policy, counting)
    asked shouldBe 1
    clock.setTo(t0.plus(AddressFailover.CacheFor))
    failover.lookup("a.example", policy, counting)
    thePoint {
      asked shouldBe 2
    }
  }

  it should "hold a lookup for the longer of the cache time and the memory of failures" in {
    def heldAfterFiveSeconds(remember: Long, cacheFor: Long): Long = {
      val clock    = new MutableClock(t0)
      val failover = new AddressFailover(clock, FailoverMode.Active, java.time.Duration.ofSeconds(remember), java.time.Duration.ofSeconds(cacheFor))
      failover.lookup("a.example", policy, both)
      clock.setTo(t0.plusSeconds(5))
      failover.heldLookups
    }
    heldAfterFiveSeconds(remember = 1, cacheFor = 10) shouldBe 1
    thePoint {
      heldAfterFiveSeconds(remember = 10, cacheFor = 1) shouldBe 1
    }
  }

  "the JDK resolver" should "answer a reverse lookup from the resolver it wraps, untouched by the failover" in {
    val base = new java.net.spi.InetAddressResolver {
      override def lookupByName(host: String, policy: java.net.spi.InetAddressResolver.LookupPolicy): java.util.stream.Stream[InetAddress] =
        java.util.stream.Stream.of(dead)
      override def lookupByAddress(address: Array[Byte]): String = "reverse-of-" + address.length
    }
    new FailoverAddressResolver(new AddressFailover(new MutableClock(t0), FailoverMode.Active), base)
      .lookupByAddress(dead.getAddress) shouldBe "reverse-of-4"
  }

  "the JDK resolver provider" should "be named for the failover" in {
    new FailoverAddressResolverProvider().name() shouldBe "kinowo-address-failover"
  }

  "connectFailed" should "say no address is left once every one has failed, so a host down everywhere is not asked again" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe true
    failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe false
    failover.connectFailed("one.example", t0) shouldBe false // never resolved here: nothing known to try next
  }

  "retryNext" should "blame nothing and send nothing again for a failure the next address cannot cure" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    failover.retryNext(ConnectCure.Incurable, "tickets.ocinegavarres.es", t0) shouldBe false
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
    failover.retryNext(ConnectCure.Curable, "tickets.ocinegavarres.es", t0) shouldBe true
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
  }

  // 2026-12-15 14:35: the reboot of the node the cluster's DNS ran on failed every lookup for a minute. Each failure blamed
  // an IPv4 address of the lookup held from before, so the IPv6 ones, unreachable from the cluster, were tried first for the
  // next 30 min: TMDB and IMDb stayed "Network is unreachable" long after DNS was back.
  it should "keep the order of a host whose lookups fail, so it is reached again as soon as they answer" in {
    val clock      = new MutableClock(t0)
    val failover   = new AddressFailover(clock, FailoverMode.Active)
    val ipv6       = InetAddress.getByAddress(Array[Byte](0x26, 0, 0x90.toByte, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1))
    val dualStack  = (_: String) => Seq(live, ipv6)
    val unresolved = new java.net.ConnectException()
    unresolved.initCause(new java.nio.channels.UnresolvedAddressException())
    failover.lookup("api.themoviedb.org", policy, dualStack)
    clock.setTo(t0.plusSeconds(60))
    failover.retryNext(HttpTransport.cureOf(unresolved, proxy = None, tried = 1), "api.themoviedb.org", clock.instant()) shouldBe false
    clock.setTo(t0.plusSeconds(120))
    thePoint {
      failover.lookup("api.themoviedb.org", policy, dualStack) shouldBe Seq(live, ipv6)
    }
  }

  "connectFailed" should "not blame the next address for a connect begun before the order moved" in {
    val clock    = new MutableClock(t0)
    val failover = new AddressFailover(clock, FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    clock.setTo(t0.plusSeconds(2))
    failover.connectFailed("tickets.ocinegavarres.es", t0.plusSeconds(1)) shouldBe true // a connect begun at +1 s
    failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe true                 // one begun at 0, to the same dead address
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
  }

  it should "move nothing in a JVM that keeps lookups itself, where which address a connect went to is unknown" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.OrderOnly)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe false
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
  }

  // Every host the JVM ever resolved was held for the process's life, expired lookups included: the worker's venue and
  // poster hosts, thousands over a week between deploys.
  "the lookups held" should "let go of a host nothing asked for within the time a failure is remembered" in {
    val clock    = new MutableClock(t0)
    val failover = new AddressFailover(clock, FailoverMode.Active)
    (1 to 50).foreach(i => failover.lookup(s"host$i.example", policy, both))
    failover.heldLookups shouldBe 50
    clock.setTo(t0.plus(AddressFailover.Remember).plusSeconds(1))
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    thePoint {
      failover.heldLookups shouldBe 1
    }
  }

  it should "still fail a connect over to the next address once its lookup is past its cache time" in {
    val clock    = new MutableClock(t0)
    val failover = new AddressFailover(clock, FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    clock.setTo(t0.plus(AddressFailover.CacheFor).plusSeconds(20)) // a slow connect, begun on the lookup's last second
    failover.connectFailed("tickets.ocinegavarres.es", t0.plus(AddressFailover.CacheFor).minusSeconds(1)) shouldBe true
    failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
  }

  "jvmCachesLookups" should "read the JDK's cache TTL as the JDK does: the security property, else the system one, else 30 s" in {
    AddressFailover.jvmCachesLookups(_ => None, _ => None) shouldBe true
    AddressFailover.jvmCachesLookups(Map("networkaddress.cache.ttl" -> "0").get, _ => None) shouldBe false
    AddressFailover.jvmCachesLookups(_ => None, Map("sun.net.inetaddr.ttl" -> "0").get) shouldBe false
    AddressFailover.jvmCachesLookups(Map("networkaddress.cache.ttl" -> "30").get, Map("sun.net.inetaddr.ttl" -> "0").get) shouldBe true
  }
}
