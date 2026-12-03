package services.identity.agreement

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.vocabulary.Dependency

/** A correction read afresh, with its receipt (`reads`), to store: what it waits on, if anything. */
private[agreement] final case class CorrectionFiling(correction: StoredCorrection, reads: Map[Dependency, Long], waiting: Option[ClusterWait]) {
  /** The take's correction as stored under `key`, over listings digesting to `digest`, decided under `rules`. */
  def verdict(key: String, digest: Long, rules: String): StoredVerdict =
    StoredVerdict(key, digest, reads, agreed = None, rules = rules, filled = None, correction = Some(correction), refused = None)
}

private[agreement] object CorrectionFiling {
  /** The correction `read` afresh over listings digesting to `digest`, to store with its receipt and what it waits on. */
  def of(read: CorrectionKeys.Read, digest: Long): CorrectionFiling = {
    val (correction, waits) = read.value
    CorrectionFiling(correction, read.reads, waits.map(ClusterWait(digest, _)))
  }
}
