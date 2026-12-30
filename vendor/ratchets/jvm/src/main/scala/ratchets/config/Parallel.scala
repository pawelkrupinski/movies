package ratchets.config

import scala.jdk.CollectionConverters.*
import scala.util.Try

/** Independent work over many elements, spread over the JVM's cores (its common pool: none is made here). */
private[ratchets] object Parallel {

  /** `f` over every element, the results in the elements' order. An `f` that throws fails the call with its own exception,
    * the first in that order.
    */
  def map[A, B](elements: Seq[A])(f: A => B): Seq[B] =
    elements.toIndexedSeq.asJava.parallelStream.map(a => Try(f(a))).toList.asScala.toSeq.map(_.fold(error => throw error, identity))
}
