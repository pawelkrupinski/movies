package services.events

import java.util.concurrent.CopyOnWriteArrayList

import scala.util.control.NonFatal

import play.api.Logging
import models.DomainEvent

/**
 * Publish/subscribe bus carrying `DomainEvent`s. Per CLAUDE.md DIP guidance,
 * consumers depend on this trait; `InProcessEventBus` is the production
 * (and only) implementation.
 */
trait EventBus {
  /** Register a handler. The bus uses `applyOrElse`, so the handler only
   *  needs to match the cases it cares about. */
  def subscribe(handler: PartialFunction[DomainEvent, Unit]): Unit

  /** Invoke every subscriber on the caller's thread. Throwing handlers are
   *  logged and skipped — a buggy listener can't break the bus or other
   *  listeners. */
  def publish(event: DomainEvent): Unit
}

class InProcessEventBus extends EventBus with Logging {
  // CopyOnWriteArrayList: writes (subscribe) are rare and happen at startup;
  // reads (publish) are hot and want a stable snapshot without locking.
  private val listeners = new CopyOnWriteArrayList[PartialFunction[DomainEvent, Unit]]()

  def subscribe(handler: PartialFunction[DomainEvent, Unit]): Unit = { val _ = listeners.add(handler) } // a list: the add always lands

  def publish(event: DomainEvent): Unit = {
    val it = listeners.iterator()
    while it.hasNext do {
      val pf = it.next()
      try pf.applyOrElse(event, (_: DomainEvent) => ()) catch {
        case NonFatal(exception) =>
          logger.error(s"Event listener failed for $event: ${exception.getMessage}")
      }
    }
  }
}
