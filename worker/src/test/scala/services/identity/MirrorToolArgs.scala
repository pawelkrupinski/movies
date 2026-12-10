package services.identity

import models.Country

/** The command line of a tool reading the local prod mirror: the country's code first, `--name value` options after. */
final class MirrorToolArgs(args: Seq[String]) {
  val country: Country = {
    val code = args.headOption.getOrElse(sys.error("a country code"))
    Country.all.find(_.code == code).getOrElse(sys.error(s"no country $code"))
  }

  def opt(name: String): Option[String] = args.toList.sliding(2).collectFirst { case List(`name`, value) => value }
}
