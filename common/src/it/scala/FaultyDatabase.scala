package tools

/** A driver database that answers like the real one except the calls named in `failing`, which fail as the driver does (a
 *  failed publisher, not a throw): a `listIndexes` of any collection of it, or a `runCommand` of its own. */
object FaultyDatabase {
  import java.lang.reflect.{InvocationTargetException, Method, Proxy}
  import com.mongodb.reactivestreams.client.MongoDatabase as DriverDatabase
  import org.reactivestreams.{Publisher, Subscriber, Subscription}

  /** `body` run over database `name` of the server at `uri` through a client of its own, closed after, with `failing` calls failing as `error`. */
  def over(uri: String, name: String, failing: String => Boolean, error: Throwable)(body: org.mongodb.scala.MongoDatabase => Unit): Unit = {
    val client = com.mongodb.reactivestreams.client.MongoClients.create(com.mongodb.MongoClientSettings.builder()
      .applyConnectionString(com.mongodb.ConnectionString(uri)).codecRegistry(org.mongodb.scala.MongoClient.DEFAULT_CODEC_REGISTRY).build())
    try body(org.mongodb.scala.MongoDatabase(apply(client.getDatabase(name), failing, error)))
    finally client.close()
  }

  def apply(real: DriverDatabase, failing: String => Boolean, error: Throwable): DriverDatabase =
    proxy[DriverDatabase](real) { (method, args) =>
      if failing(method.getName) then failedPublisher(method, error)
      else if method.getName == "getCollection" then {
        val collection = invoke(real, method, args).asInstanceOf[com.mongodb.reactivestreams.client.MongoCollection[?]]
        proxy[com.mongodb.reactivestreams.client.MongoCollection[?]](collection) { (inner, innerArgs) =>
          if failing(inner.getName) then failedPublisher(inner, error) else invoke(collection, inner, innerArgs)
        }
      }
      else invoke(real, method, args)
    }

  private def invoke(target: AnyRef, method: Method, args: Array[AnyRef]): AnyRef =
    try method.invoke(target, Option(args).getOrElse(Array.empty[AnyRef])*)
    catch { case wrapped: InvocationTargetException => throw wrapped.getCause }

  private def proxy[A](real: AnyRef)(handle: (Method, Array[AnyRef]) => AnyRef): A =
    Proxy.newProxyInstance(getClass.getClassLoader, real.getClass.getInterfaces.filter(_.isInterface), (_, method, args) => handle(method, args)).asInstanceOf[A]

  /** A publisher of the method's own return type (a find, a list) that fails the moment it is subscribed to. */
  private def failedPublisher(method: Method, error: Throwable): AnyRef = {
    val failing: Subscriber[? >: AnyRef] => Unit = subscriber => {
      subscriber.onSubscribe(new Subscription { def request(n: Long): Unit = (); def cancel(): Unit = () })
      subscriber.onError(error)
    }
    Proxy.newProxyInstance(getClass.getClassLoader, Array[Class[?]](method.getReturnType, classOf[Publisher[?]]).distinct, (self, called, args) =>
      if called.getName == "subscribe" then { failing(args(0).asInstanceOf[Subscriber[AnyRef]]); null } else if called.getReturnType.isInstance(self) then self else null)
  }
}
