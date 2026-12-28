package controllers

import models.{CitySlug, User}
import play.api.mvc.Session

/**
 * The decisions of [[SsoController]]'s handoff legs, over values the controller has already read: where
 * `ssoStart` sends the visitor, and what session `ssoFinish` ends with. Pure: the user lookup, the code
 * mint and the redirect itself stay in the controller.
 */
object SsoHandoff {

  /** What `ssoStart` knows once it has read the request and looked the session's user up.
   *  `picksCity`: the visitor named a country in the picker. `city`, `next`, `bind`: the raw query values.
   *  `sameOrigin`: `target` shares this request's origin, so the cookie is already there. */
  final case class Ask(
    target:     String,
    picksCity:  Boolean,
    city:       Option[String],
    next:       Option[String],
    bind:       Option[String],
    sameOrigin: Boolean,
    user:       Option[User]
  )

  /** The answer to an [[Ask]]. */
  enum Leg {
    /** Redirect to `url`: a landing, or the far side's codeless `finish`. */
    case Go(url: String)

    /** Mint a one-shot code for `user`, bound to `binding`, and redirect to [[mintedUrl]] with it. */
    case Mint(user: User, binding: String, target: String, onward: Seq[(String, String)])

  }

  /** Where a [[Leg.Mint]] redirects once its code is minted. */
  def mintedUrl(mint: Leg.Mint, code: String): String =
    s"${mint.target}${SsoController.SsoFinishPath}${SignInFlow.query(("code" -> code) +: mint.onward)}"

  /** The leg of the handoff `ask` calls for: the plain landing when there is no session to hand over (or none
   *  is needed), else the next leg of the pairing (see [[SsoController.ssoStart]]). */
  def leg(ask: Ask): Leg = {
    // `city=` rides ALONGSIDE `to` (which is matched verbatim against the deployed base URLs) and is
    // re-validated against the TARGET country's own cities, never trusted: a visitor controls it. A country
    // named without a (valid) city lands on that country's picker, not a bare landing a stale `city`
    // cookie would bounce.
    val pick     = if ask.picksCity || ask.city.exists(_.nonEmpty) then LandingController.PickCityQuery else ""
    val citySlug = SsoController.validatedCitySlug(ask.target, ask.city)
    val landing  = Leg.Go(citySlug.map(s => s"${ask.target}/$s/").getOrElse(s"${ask.target}/$pick"))
    ask.user match {
      // NOTHING TO HAND OVER, and the marker matters: this endpoint is also reached unprompted, by a
      // signed-out arrival probing for a session on the other domain; a bare landing could not tell a first
      // visit from one just answered, and it would probe again. Same origin: the cookie is already there.
      case None                      => landing
      case Some(_) if ask.sameOrigin => landing
      case Some(user)                => session(ask, user, onward(citySlug, pick, ask.next))
    }
  }

  private def onward(citySlug: Option[CitySlug], pick: String, next: Option[String]): Seq[(String, String)] =
    citySlug.map(slug => LandingController.CityParam -> slug.value).toSeq ++
      (if citySlug.isEmpty && pick.nonEmpty then Seq(LandingController.PickCityParam -> LandingController.PickCityValue) else Nil) ++
      SsoController.switchTarget(next).map("next" -> _)

  /** The two legs of a signed-in handoff: without `bind`, the far side's finish, to be given a binding;
   *  back with one, a code minted for it. */
  private def session(ask: Ask, user: User, onward: Seq[(String, String)]): Leg =
    ask.bind.filter(_.nonEmpty) match {
      case None          => Leg.Go(s"${ask.target}${SsoController.SsoFinishPath}${SignInFlow.query(onward)}")
      case Some(binding) => Leg.Mint(user, binding, ask.target, onward)
    }

  /** The sibling's `ssoStart` a codeless `finish` is to ask for a binding (and none when a code is being spent). */
  def bindingSibling(code: Option[String], sibling: Option[String]): Option[String] =
    sibling.filter(_ => code.isEmpty)

  /** `cleared`, carrying the user a spent handoff code named, when it named one. */
  def sessionAfter(cleared: Session, user: Option[User]): Session =
    user.fold(cleared)(SignedInUser.establish(cleared, _))
}
