package services.config

import tools.Env

/** The `/admin/config` page's side of the live config (web only): every non-secret knob every process published
 *  ([[EnvRegistryStore]]) with its active override, and the operator's flips into the override store
 *  ([[EnvOverrideStore]]) that [[EnvConfigService]] carries to every process. Secrets are never listed nor flipped
 *  ([[EnvKnobClassifier]]). */
class EnvConfigAdmin(overrides: EnvOverrideStore, registry: EnvRegistryStore) {
  private def isSecret(key: String): Boolean = EnvKnobClassifier.isSecret(key)

  /** Every non-secret knob, merged across apps, with its active override —
   *  sorted by key for a stable page. */
  def rows(): Seq[EnvConfigRow] = {
    val overrideMap = overrides.all()
    registry.all()
      .filterNot(k => isSecret(k.key))
      .groupBy(_.key)
      .toVector
      .sortBy(_._1)
      .flatMap { case (key, knobs) =>
        val sorted = knobs.sortBy(_.app)
        sorted.headOption.map { first =>
          EnvConfigRow(
            key           = key,
            kind          = first.kind,
            default       = sorted.flatMap(_.default).headOption,
            apps          = sorted.map(k => AppValue(k.app, k.current)),
            overrideValue = overrideMap.get(key)
          )
        }
      }
  }

  /** Apply an override. Rejected for an unknown or secret key, or for a value that
   *  doesn't parse for the knob's numeric type — so the page can't poke a
   *  non-numeric value into an Int/Long knob or flip a credential. */
  def set(key: String, value: String): FlipOutcome =
    acceptedValue(key, value).fold(FlipOutcome.Rejected)(stored => FlipOutcome.of(overrides.set(key, stored)))

  /** The value to store for `key`: its trimmed `value` when the key is a known, non-secret knob and the value parses
   *  for the knob's kind; None otherwise. */
  private def acceptedValue(key: String, value: String): Option[String] =
    knobKind(key).filter(validValue(_, value)).map(_ => value.trim)

  /** Remove an override ("reset to default / env"). Rejected for a secret /
   *  unknown key. Idempotent for a key with no override. */
  def reset(key: String): FlipOutcome =
    if knobKind(key).isEmpty then FlipOutcome.Rejected else FlipOutcome.of(overrides.clear(key))

  /** The registered kind for a known, non-secret key. */
  private def knobKind(key: String): Option[Env.Kind] =
    if isSecret(key) then None
    else registry.all().find(_.key == key).map(_.kind)

  private def validValue(kind: Env.Kind, value: String): Boolean = kind match {
    case Env.Kind.Int  => value.trim.toIntOption.isDefined
    case Env.Kind.Long => value.trim.toLongOption.isDefined
    case Env.Kind.Str  => value.nonEmpty
  }

}

/** What became of an operator's flip: applied everywhere it is read, rejected for its key or value, or not stored
 *  (the override store could not be written, so nothing changed). */
enum FlipOutcome {
  case Applied, Rejected, NotStored
}

object FlipOutcome {
  def of(stored: Boolean): FlipOutcome = if stored then Applied else NotStored
}
