package tools

/** The residential proxy's egress as fetches: one [[RealHttpFetch]] per Decodo pool IP, each pinned
 *  with its own cookie jar — or None when the proxy isn't configured (no `DECODO_PROXY_*` secrets:
 *  local, CI, fixture replay). Shared by the worker's egress wiring and the tools that reach the
 *  same Cloudflare-blocked sites, so neither builds the shards its own way. */
object ResidentialShards {
  def apply(config: Option[ProxyConfig], tls: javax.net.ssl.SSLContext, getFailures: GetFailures): Option[IndexedSeq[RealHttpFetch]] =
    config.map(_.perPort.map(cfg => new RealHttpFetch(Some(cfg), tls, getFailures = getFailures)).toIndexedSeq)

  /** The shards of the proxy these credentials sign in to; `getFailures` says whether a retry is built above them. */
  def fromCredentials(user: Option[ProxyUser], password: Option[ProxyPassword], tls: javax.net.ssl.SSLContext,
                      getFailures: GetFailures = GetFailures.WarnedHere): Option[IndexedSeq[RealHttpFetch]] =
    ResidentialShards(ResidentialProxy.fromCredentials(user, password), tls, getFailures)
}
