package controllers

import tools.DriverEquality.given

import play.api.Mode
import play.api.mvc.Result
import play.api.mvc.Results.NotFound

/**
 * Dev-only gating shared by the controllers. The navbar Debug tab and every
 * `/debug` endpoint are hidden in production so the cache contents aren't
 * exposed on a deployed instance. The mode is the one Play derived for itself
 * (Prod under the production launcher) unless `APP_MODE` overrides it — see
 * `AppLoader`, and why forcing Dev when it was unset once leaked these pages.
 */
object DevMode {
  /** The flag the navbar uses to gate the Debug tab. */
  def enabled(environment: Mode): Boolean = environment != Mode.Prod

  /** `result`, except in production where every dev endpoint 404s. */
  def gate(environment: Mode)(result: => Result): Result =
    if environment == Mode.Prod then NotFound("dev-only endpoint") else result

  /** [[gate]] for a page whose result is composed from reads still under way: production 404s without starting them. */
  def gateAsync(environment: Mode)(result: => scala.concurrent.Future[Result]): scala.concurrent.Future[Result] =
    if environment == Mode.Prod then scala.concurrent.Future.successful(NotFound("dev-only endpoint")) else result
}
