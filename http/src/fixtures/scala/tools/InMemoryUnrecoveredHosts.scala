package tools

import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters._

/** The hosts in a spec's memory. A test double: production keeps them in Mongo (`MongoUnrecoveredHosts`) or, with no
 *  database, nowhere ([[UnrecoveredHosts.none]]); the Mongo codec has its own specs. */
final class InMemoryUnrecoveredHosts extends UnrecoveredHosts {
  private val hosts = new ConcurrentHashMap[String, UnrecoveredHosts.Host]()
  def load(): Seq[UnrecoveredHosts.Host] = hosts.values.asScala.toSeq.sortBy(_.host)
  def failed(host: UnrecoveredHosts.Host): Unit = { hosts.put(host.host, host); () }
  def recovered(host: String): Unit = { hosts.remove(host); () }
}
