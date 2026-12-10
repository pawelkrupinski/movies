package services.identity.vocabulary

/**
 * An [[services.identity.measures.EvidenceNode]]'s id within one resolve (CLAUDE.md, "Typed ids, not strings"): its smallest listing's sort key. What the
 * pools, the scores and the clusters of one resolve know the node by, stored nowhere.
 */
opaque type NodeId = String

object NodeId {
  def apply(value: String): NodeId = value
  extension (id: NodeId) def value: String = id
  given CanEqual[NodeId, NodeId] = CanEqual.derived
  given Ordering[NodeId] = Ordering.String
}
