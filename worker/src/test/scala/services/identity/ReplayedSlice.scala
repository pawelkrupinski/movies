package services.identity

import scripts.IdentitySlice
import services.identity.measures.Listing

import java.nio.file.Path
import java.time.{Clock, ZoneOffset}

/**
 * A committed slice read and replayed from its recording: its answers served by [[tools.SliceHttp.Replaying]], its
 * reads clocked at the recording's moment ([[reads]]) or at another ([[readsAt]]), its listings sorted and de-duplicated.
 */
final class ReplayedSlice(val slice: IdentitySlice.Slice) {
  private val replaying = new tools.SliceHttp.Replaying(slice.http)

  def readsAt(clock: Clock): IdentitySlice.Reads =
    new IdentitySlice.Reads(slice.country, replaying, replaying.gaps, clock, slice.filed, tools.ProdState.none)

  val reads: IdentitySlice.Reads = readsAt(Clock.fixed(slice.recordedAt, ZoneOffset.UTC))

  /** The reads' lookups, each question answered once ([[scripts.IdentityDrift.memo]]). */
  lazy val lookups: IdentityLookups = scripts.IdentityDrift.memo(reads)

  /** The core and context listings, in the resolver's order, one a key. */
  lazy val listings: Seq[Listing] = (slice.core ++ slice.context).sorted.distinctBy(_.key)
}

object ReplayedSlice {
  def apply(dir: Path): ReplayedSlice = new ReplayedSlice(IdentitySlice.readSlice(dir))
}
