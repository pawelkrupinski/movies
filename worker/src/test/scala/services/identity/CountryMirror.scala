package services.identity

import models.Country
import org.mongodb.scala.{MongoClient, MongoDatabase}
import services.titles.TitleNormalizer

/** One country's database on the local prod mirror (read-only), with what a tool resolves its corpus by. */
final case class CountryMirror(database: MongoDatabase, normalizer: TitleNormalizer, inputs: ResolveInputs)

object CountryMirror {
  /** `read` over the country's database on `client`, closed after. */
  def reading[A](client: MongoClient, country: Country)(read: CountryMirror => A): A =
    try {
      val database = client.getDatabase(_root_.settings.MongoMirror.databaseFor(country.mongoDb))
      read(CountryMirror(database, TitleNormalizer.forCountry(country), ResolveInputs.of(new MongoPinStore(Some(database)).all())))
    } finally client.close()
}
