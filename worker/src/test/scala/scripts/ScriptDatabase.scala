package scripts

import org.mongodb.scala.MongoDatabase
import services.{MongoConnection, MongoRequirement}
import settings.ProcessConfiguration

/** The database a script works on, as its configuration names it: the script ends at once when that does not open. */
object ScriptDatabase {
  def open(configuration: ProcessConfiguration): (MongoConnection, MongoDatabase) = {
    val connection = new MongoConnection(configuration.toolMongoConnection, MongoRequirement.Required)
    (connection, connection.database.getOrElse { println("Could not open the database — is MONGODB_URI set?"); sys.exit(1) })
  }
}
