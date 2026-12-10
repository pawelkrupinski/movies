package tools

/** `DECODO_PROXY_USER` — the residential egress's user. */
opaque type ProxyUser = String
object ProxyUser { def apply(value: String): ProxyUser = value; extension (x: ProxyUser) def value: String = x; given CanEqual[ProxyUser, ProxyUser] = CanEqual.derived }
/** `DECODO_PROXY_PASS` — the residential egress's password. */
opaque type ProxyPassword = String
object ProxyPassword { def apply(value: String): ProxyPassword = value; extension (x: ProxyPassword) def value: String = x; given CanEqual[ProxyPassword, ProxyPassword] = CanEqual.derived }
