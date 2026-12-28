package controllers

import javax.inject.Inject

import scala.concurrent.{ExecutionContext, Future}

import org.apache.pekko.stream.Materializer
import play.api.mvc.{Filter, RequestHeader, Result}

/**
 * Adds a Content-Security-Policy header (and a small set of related
 * security headers) to every response. CSP shrinks the XSS blast
 * radius: even if an attacker plants a payload inside film data or a
 * search query, the browser refuses to execute it unless it matches
 * one of the allowed sources below.
 *
 * The policy keeps `'unsafe-inline'` for both `script-src` and
 * `style-src` because every template has hand-written inline
 * `<script>` and `<style>` blocks. Tightening to nonces is the next
 * iteration — it would touch every inline block in the view layer.
 *
 * Allow-lists below trace the actual external surfaces the app uses:
 *
 *  - `*.sentry-cdn.com` / `sentry.io` for the optional Sentry SDK
 *    loaded via [[views.html._errorTracking]] when `SENTRY_LOADER_URL`
 *    is set. Wildcarded because Sentry uses region-specific CDN
 *    subdomains (`js-de.sentry-cdn.com`, etc.).
 *  - `googletagmanager.com` / `google-analytics.com` for the optional
 *    GA4 tag loaded via [[views.html._analytics]] when
 *    `GA_MEASUREMENT_ID` is set. Both endpoints stay listed even
 *    when the env vars aren't set; an absent script tag means
 *    nothing connects, so the policy is harmless.
 *  - YouTube and Vimeo's player for the trailer `<iframe>` the /movie page
 *    renders — every host `models.TrailerEmbed.embedUrlFor` can produce.
 *
 * Image sources are wide (`https:` + `data:`) because cinema CDNs
 * resolve to many different hosts and they shift over time — pinning
 * them risks breaking the page for posters when a cinema updates
 * their CDN.
 */
class CspFilter @Inject() (
  override val mat: Materializer,
  executionContext: ExecutionContext,
) extends Filter {

  // `Future.map` below asks for one; a constructor `using` parameter list cannot follow `@Inject()` under -source:future.
  private given ExecutionContext = executionContext

  private val csp: String = CspFilter.Default

  override def apply(next: RequestHeader => Future[Result])(rh: RequestHeader): Future[Result] =
    next(rh).map { result =>
      // Don't overwrite an upstream CSP if some controller has set
      // one explicitly — they win. Same goes for the other headers
      // below; most upstreams won't touch them.
      val withCsp =
        if result.header.headers.contains("Content-Security-Policy") then result
        else result.withHeaders("Content-Security-Policy" -> csp)

      withCsp.withHeaders(
        "X-Content-Type-Options" -> "nosniff",
        "Referrer-Policy"        -> "strict-origin-when-cross-origin",
        // `interest-cohort=()` opts the site out of FLoC / Topics
        // ad-tracking experiments; camera/microphone are unused
        // features blocked so a future leaked dependency can't quietly
        // turn them on. `geolocation=(self)` allows *only* same-origin
        // scripts to request a fix — the `/` landing page uses it to
        // auto-detect the nearest supported city (see landing.scala.html);
        // a blanket `geolocation=()` would silently break that feature
        // and log a permissions-policy violation to the console.
        "Permissions-Policy"     -> "camera=(), microphone=(), geolocation=(self), interest-cohort=()",
      )
    }
}

object CspFilter {
  /** Where the Google Fonts stylesheet is served from, and where the font files it names are. */
  private val GoogleFontsStyles = "https://fonts.googleapis.com"
  private val GoogleFontsFiles  = "https://fonts.gstatic.com"

  private def policy(googleFonts: Boolean): String = {
    val styles = if googleFonts then s" $GoogleFontsStyles" else ""
    val fonts  = if googleFonts then s" $GoogleFontsFiles" else ""
    Seq(
      "default-src 'self'",
      "script-src 'self' 'unsafe-inline' https://*.sentry-cdn.com https://www.googletagmanager.com https://www.google-analytics.com",
      s"style-src 'self' 'unsafe-inline'$styles",
      "img-src 'self' data: https:",
      s"font-src 'self' data:$fonts",
      "connect-src 'self' https://*.sentry.io https://*.google-analytics.com https://*.googletagmanager.com",
      "frame-src https://www.youtube.com https://www.youtube-nocookie.com https://player.vimeo.com",
      "object-src 'none'",
      "base-uri 'self'",
      "form-action 'self'",
      "frame-ancestors 'none'",
    ).mkString("; ")
  }

  /** Every page of the public site. */
  val Default: String = policy(googleFonts = false)

  /** The dev-only review pages (`/debug/review*`), which set the published review pages' Google fonts: the
   *  site's policy plus the two Google Fonts hosts. A controller's own CSP wins over [[Default]]. */
  val WithGoogleFonts: String = policy(googleFonts = true)
}
