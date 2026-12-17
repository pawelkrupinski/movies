package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.InetAddress
import java.net.spi.InetAddressResolver.LookupPolicy
import java.time.Instant
import tools.ThePoint.thePoint

/** ES "Ocine Gavarres" (tickets.ocinegavarres.es, 2026-11-10..15): two addresses, one dropping every connection, and the
 *  JDK's client tried only the first — 10 h of failed scrapes at a time while the other answered. A host's addresses are
 *  handed out reachable first, and a request whose connect fails goes again to the next (end to end, in a JVM of its
 *  own: AddressFailoverIntegrationSpec). */
class AddressFailoverSpec extends AnyFlatSpec with Matchers {
  private val t0      = Instant.parse("2026-11-15T10:00:00Z")
  private val policy  = LookupPolicy.of(LookupPolicy.IPV4)
  // built from their bytes: no lookup, no connection
  private val dead    = InetAddress.getByAddress(Array[Byte](91, 126, 240.toByte, 89))
  private val live    = InetAddress.getByAddress(Array[Byte](213.toByte, 97, 37, 173.toByte))
  private val both    = (_: String) => Seq(dead, live)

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

  "connectFailed" should "say no address is left once every one has failed, so a host down everywhere is not asked again" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    thePoint {
      failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe true
      failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe false
      failover.connectFailed("one.example", t0) shouldBe false // never resolved here: nothing known to try next
    }
  }

  "retryNext" should "blame nothing and send nothing again for a failure the next address cannot cure" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.Active)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    thePoint {
      failover.retryNext(ConnectCure.Incurable, "tickets.ocinegavarres.es", t0) shouldBe false
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
      failover.retryNext(ConnectCure.Curable, "tickets.ocinegavarres.es", t0) shouldBe true
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
    }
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
    thePoint {
      failover.connectFailed("tickets.ocinegavarres.es", t0.plusSeconds(1)) shouldBe true // a connect begun at +1 s
      failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe true                 // one begun at 0, to the same dead address
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
    }
  }

  it should "blame each address once when two connects begun together fail together" in {
    val failers = java.util.concurrent.Executors.newFixedThreadPool(2)
    SpecPool.shuttingDown(failers) {
      thePoint {
        (1 to 2000).foreach { round =>
          val failover = new AddressFailover(new MutableClock(t0.plusSeconds(1)), FailoverMode.Active)
          failover.lookup("race.example", policy, both)
          val barrier = new java.util.concurrent.CyclicBarrier(2)
          val two = (1 to 2).map(_ => failers.submit(() => { barrier.await(); failover.connectFailed("race.example", t0) }))
          two.foreach(_.get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
          withClue(s"round $round: both began at t0 against the same dead address, so only it is unreachable: ") {
            failover.lookup("race.example", policy, both) shouldBe Seq(live, dead)
          }
        }
      }
    }
  }

  it should "move nothing in a JVM that keeps lookups itself, where which address a connect went to is unknown" in {
    val failover = new AddressFailover(new MutableClock(t0), FailoverMode.OrderOnly)
    failover.lookup("tickets.ocinegavarres.es", policy, both)
    thePoint {
      failover.connectFailed("tickets.ocinegavarres.es", t0) shouldBe false
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(dead, live)
    }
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
    thePoint {
      failover.connectFailed("tickets.ocinegavarres.es", t0.plus(AddressFailover.CacheFor).minusSeconds(1)) shouldBe true
      failover.lookup("tickets.ocinegavarres.es", policy, both) shouldBe Seq(live, dead)
    }
  }

  "jvmCachesLookups" should "read the JDK's cache TTL as the JDK does: the security property, else the system one, else 30 s" in {
    thePoint {
      AddressFailover.jvmCachesLookups(_ => None, _ => None) shouldBe true
      AddressFailover.jvmCachesLookups(Map("networkaddress.cache.ttl" -> "0").get, _ => None) shouldBe false
      AddressFailover.jvmCachesLookups(_ => None, Map("sun.net.inetaddr.ttl" -> "0").get) shouldBe false
      AddressFailover.jvmCachesLookups(Map("networkaddress.cache.ttl" -> "30").get, Map("sun.net.inetaddr.ttl" -> "0").get) shouldBe true
    }
  }
}
