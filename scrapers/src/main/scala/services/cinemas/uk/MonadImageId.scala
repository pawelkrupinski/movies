package services.cinemas.uk

/** An image's id in a Monad box office: what its image handler is asked for. */
opaque type MonadImageId = String

object MonadImageId {
  def apply(value: String): MonadImageId = value
  extension (id: MonadImageId) def value: String = id
  given CanEqual[MonadImageId, MonadImageId] = CanEqual.derived
}
