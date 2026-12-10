package models

/** Whether a generated page names one town or a cluster of towns ("X i okolice", "X area"). */
enum PageSpan {
  case SingleTown, TownCluster
}

object PageSpan {
  /** The generated table's `true` / `false` cell. */
  def fromCell(cell: String): PageSpan = if (cell.toBoolean) TownCluster else SingleTown
}
