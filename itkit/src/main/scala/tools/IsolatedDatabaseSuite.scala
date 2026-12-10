package tools

import scala.concurrent.{Await, Future}

import org.scalatest.{Assertions, BeforeAndAfterAll, Suite}

/** A suite whose tests share one database nobody else sees, opened when first used and dropped when the suite ends. */
trait IsolatedDatabaseSuite extends IntegrationMongoSuite with BeforeAndAfterAll { this: Suite & Assertions =>

  /** What the database is for: the part of its name that says whose it is, should a killed run leave it behind. */
  protected def databasePurpose: String

  protected final lazy val isolated: IsolatedMongoDatabase = IsolatedMongoDatabase.open(mongoTarget, databasePurpose)

  override protected def afterAll(): Unit = try isolated.drop() finally super.afterAll()

  /** `operation`'s answer, within the bound every spec's own Mongo operation gets. */
  protected final def await[A](operation: Future[A]): A = Await.result(operation, SpecTimeouts.Io)
}
