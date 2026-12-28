package controllers

import scala.util.{Failure, Success, Try}

import models.{Country, ListingKey}
import play.api.mvc.{Result, Results}
import services.identity.measures.ResolverDecision

/** What the review listing pages answer from what [[ReviewListingReads]] read: the refusal for an unknown
 *  country, a mirror that holds none or a failed read, the listings a title is billed as, and the line saying
 *  there are none. Pure: no read, no store. */
object ReviewListingAnswer {

  /** The listings billed as the title asked, and the near ones to pick from when none is. */
  final case class Billed(country: Country, keys: Seq[ListingKey], near: Seq[ListingKey])

  /** The country's billed listings, or the answer that stands in for them. */
  def billed(country: String, found: Option[(Country, Try[(Seq[ListingKey], Seq[ListingKey])])]): Either[Result, Billed] =
    found match {
      case None                              => Left(Results.NotFound(s"no mirror holds country $country"))
      case Some((_, Failure(e)))             => Left(Results.InternalServerError(s"could not read identity_model_families: ${e.getMessage}"))
      case Some((c, Success((keys, near)))) => Right(Billed(c, keys, near))
    }

  /** The banner line for a title no listing is billed as, even nearly. */
  def said(billed: Billed, title: String): Option[String] =
    Option.when(title.nonEmpty && billed.keys.isEmpty && billed.near.isEmpty)(s"no listing in ${billed.country.code} is billed as “$title”")

  /** The listings of `decisions` billed at `venue` as `title`, and the near ones when none is. */
  def billedAs(decisions: Seq[ResolverDecision], venue: Option[String], title: String): (Seq[ListingKey], Seq[ListingKey]) = {
    val keys = if title.isEmpty then Nil else services.review.ListingExplain.find(decisions, venue, title)
    (keys, if keys.isEmpty && title.nonEmpty then services.review.ListingExplain.near(decisions, venue, title) else Nil)
  }

  /** A cluster's "Why" fold-out: its page, or the refusal. */
  def why(country: String, cluster: String, found: Option[Try[play.twirl.api.Html]]): Result =
    found match {
      case None                => Results.NotFound(s"no cluster $cluster in $country")
      case Some(Success(html)) => Results.Ok(html)
      case Some(Failure(e))    => Results.InternalServerError(s"could not read identity_traces: ${e.getMessage}")
    }
}
