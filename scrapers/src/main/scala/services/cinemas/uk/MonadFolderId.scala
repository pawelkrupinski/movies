package services.cinemas.uk

/** A page folder's id in a Monad box office: what its list call asks the films of. */
opaque type MonadFolderId = String

object MonadFolderId {
  def apply(value: String): MonadFolderId = value
  extension (id: MonadFolderId) def value: String = id
  given CanEqual[MonadFolderId, MonadFolderId] = CanEqual.derived
}
