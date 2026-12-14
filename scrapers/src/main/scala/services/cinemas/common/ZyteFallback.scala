package services.cinemas.common

import tools.{FallbackHttpFetch, HttpFetch, HttpOutcomeRecorder, HttpTelemetry, OutcomeCounting}

/**
 * Builds the `HttpFetch` for a cinema whose origin firewall blocks both our
 * datacenter IP and the Decodo proxy: Zyte (residential ASN) primary → `direct`
 * fallback. Zyte is included only when there is an API key, so local dev and
 * the fixture-replay test wiring — neither of which carries the key — collapse
 * the chain to `direct` alone.
 *
 * `zyteApi` is the [[HttpFetch]] the Zyte API calls go through — built by the
 * composition root and handed in, by name, so it is only built when there is a key
 * to use it with.
 */
object ZyteFallback {

  def fetchFor(
    direct:  HttpFetch,
    zyteApi: => HttpFetch,
    apiKey:  Option[settings.ZyteApiKey],
    stopwatch: tools.Stopwatch,
    meter:   HttpOutcomeRecorder = HttpOutcomeRecorder.noop
  ): HttpFetch =
    chain(apiKey.map(key => new ZyteFetch(new ZyteClient(zyteApi, key))), direct, meter, stopwatch)

  /** Zyte (when there is a Zyte leg) → `direct`, with every Zyte attempt's
   *  outcome going to `meter` — the paid-egress counter; `direct` is free and is
   *  not metered here. Split from [[fetchFor]] so the composition is testable
   *  without a key or a network. */
  def chain(zyte: Option[HttpFetch], direct: HttpFetch, meter: HttpOutcomeRecorder, stopwatch: tools.Stopwatch): HttpFetch =
    zyte.fold(direct)(z => new FallbackHttpFetch(Seq("zyte" -> new HttpTelemetry(z, new OutcomeCounting(meter)), "direct" -> direct), stopwatch,
                                                  endsChain = FallbackHttpFetch.OriginAnswered))
}
