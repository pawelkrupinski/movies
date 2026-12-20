package services.identity

/** One of the largest families, taken apart: its size, the block keys holding the most of its
 *  nodes, and for each of those the nodes the family's largest piece keeps once that key is dropped
 *  — a key that alone glues the family together leaves a small piece. For a report finding why
 *  a family grew far past one film. */
final case class FamilyAnatomy(listings: Int, nodes: Int, keys: Seq[(String, Int)], withoutKey: Seq[(String, Int)],
                               connectors: Seq[(String, Seq[String])] = Nil, withoutKind: Seq[(String, Int)] = Nil) {
  def render: Seq[String] =
    s"family of $listings listing(s) in $nodes node(s)" +:
      (s"  keys by nodes: ${keys.map { case (key, count) => s"$key ×$count" }.mkString(", ")}" +:
        (withoutKind.map { case (kind, largest) => s"  without every $kind key: largest piece $largest node(s)" } ++
          withoutKey.map { case (key, largest) => s"  without $key: largest piece $largest node(s)" } ++
          connectors.map { case (node, shared) => s"  connector $node: ${shared.mkString(", ")}" }))
}
