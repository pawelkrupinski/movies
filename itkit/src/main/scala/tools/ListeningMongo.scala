package tools

import com.mongodb.event.{CommandListener, CommandStartedEvent}
import com.mongodb.{ConnectionString, MongoClientSettings}
import org.bson.codecs.{BsonDocumentCodec, EncoderContext}
import org.bson.io.BasicOutputBuffer
import org.bson.{BsonBinaryWriter, BsonDocument}
import org.mongodb.scala.MongoClient

/**
 * A Mongo client whose commands a spec watches: what the store under test asks the server (its `find`s and their
 * limits, the command names in order) and how big the server's replies are.
 */
object ListeningMongo {

  /** The settings of a client of `uri` that tells `listener` of every command, with the Scala driver's codec registry
   *  -- what `MongoClient(uri)` has: settings built by hand skip it, and the Java driver's bare registry cannot decode a
   *  Scala `Document` ("The BsonCodec can only encode to Bson"). */
  def settings(uri: String, listener: CommandListener): MongoClientSettings =
    MongoClientSettings.builder()
      .applyConnectionString(new ConnectionString(uri))
      .codecRegistry(MongoClient.DEFAULT_CODEC_REGISTRY)
      .addCommandListener(listener)
      .build()

  /** A client of the integration run's Mongo that tells `listener` of every command ([[settings]]). */
  def client(target: IntegrationMongoTarget, listener: CommandListener): MongoClient =
    MongoClient(settings(target.uri.value, listener))

  /** A listener told of each command as it starts. */
  def onStarted(started: CommandStartedEvent => Unit): CommandListener = new CommandListener {
    override def commandStarted(event: CommandStartedEvent): Unit = started(event)
  }

  /** The size of `document` encoded as BSON: a server reply's size on the wire. */
  def encodedSize(document: BsonDocument): Int = {
    val out = new BasicOutputBuffer()
    new BsonDocumentCodec().encode(new BsonBinaryWriter(out), document, EncoderContext.builder().build())
    out.getSize
  }
}
