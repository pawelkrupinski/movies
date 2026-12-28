package services.identity

import services.identity.measures.EvidenceNode
import services.identity.vocabulary.{FamilyClosure, NodeId}

/** Takes the largest families of a resolve apart into [[FamilyAnatomy]] reports; the report value itself stays data. */
object LargestFamilies {
  /** The `count` largest families of `stages`' resolve, each taken apart. */
  def largest(stages: ResolveStages)(count: Int): Seq[FamilyAnatomy] =
    stages.generation.nodes.groupBy(node => stages.families.familyOf(node.id)).values.toSeq
      .sortBy(members => -members.map(_.weight).sum).take(count).map(of(_, stages.families.blockKeysOf, stages.generation.context))

  /** `members` taken apart: the block keys holding the most of them, the largest piece left once a key (or every key of a
   *  kind) is dropped, and the nodes welding them together. */
  private def of(members: Seq[EvidenceNode], blockKeysOf: NodeId => Set[String], context: CorpusContext): FamilyAnatomy = {
    val keysOf = members.map(node => node.id -> blockKeysOf(node.id)).toMap
    val byKey  = keysOf.toSeq.flatMap { case (id, keys) => keys.map(_ -> id) }.groupMap(_._1)(_._2)
    val ranked = byKey.toSeq.map { case (key, ids) => key -> ids.size }.sortBy { case (key, count) => (-count, key) }
    FamilyAnatomy(members.map(_.weight).sum, members.size, ranked.take(25),
      ranked.take(15).map { case (key, _) => key -> largestPieceKeeping(keysOf, _ != key) },
      connectors(members, keysOf, byKey, context), withoutKind(keysOf))
  }

  /** The nodes joining the most keys other members carry: in a mesh no single key bridges, these weld it. */
  private def connectors(members: Seq[EvidenceNode], keysOf: Map[NodeId, Set[String]],
                         byKey: Map[String, Seq[NodeId]], context: CorpusContext): Seq[(String, Seq[String])] =
    members.map(node => node -> keysOf(node.id).filter(key => byKey(key).sizeIs > 1).toSeq.sorted)
      .filter(_._2.sizeIs >= 2).sortBy { case (node, shared) => (-shared.size, node.id) }.take(40)
      .map { case (node, shared) => s"${node.label} «${node.evidence.published.rawTitle.getOrElse(node.evidence.title)}»" -> shared.map(explained(_, context)) }

  /** Each title key with the inputs the segment rule read: its spread and whether it is a whole title. */
  private def explained(key: String, context: CorpusContext): String =
    if key.startsWith("t:") then s"$key(spread ${context.segmentSpread(key.drop(2))}${if context.wholeTitle(key.drop(2)) then ", whole" else ""})" else key

  /** The nodes of the family's largest piece once only the keys `kept` holds join it. */
  private def largestPieceKeeping(keysOf: Map[NodeId, Set[String]], kept: String => Boolean): Int =
    FamilyClosure.families(keysOf.map { case (id, keys) => id -> keys.filter(kept) }).groupBy(_._2).values.map(_.size).maxOption.getOrElse(0)

  /** Which KIND of key meshes it: a sanitised title or segment (t:), a search form (q:), a film members accepted (id:). */
  private def withoutKind(keysOf: Map[NodeId, Set[String]]): Seq[(String, Int)] =
    Seq("t:", "q:", "id:").map(kind => kind -> largestPieceKeeping(keysOf, key => !key.startsWith(kind))) :+
      ("t: and q:" -> largestPieceKeeping(keysOf, key => !key.startsWith("t:") && !key.startsWith("q:")))
}
