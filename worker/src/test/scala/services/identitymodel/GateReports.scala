package services.identitymodel

/** What a spec's metrics heard of the input gate and the retention: each report, as the model made it. */
final class GateReports extends IdentityModelMetrics {
  var heldReports = Seq.empty[(Int, Double)]
  var promotions  = Seq.empty[(Seq[Double], IdentityModelMetrics.Phase)]
  def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = ()
  override def held(count: Int, oldestSeconds: Double): Unit = heldReports :+= (count -> oldestSeconds)
  override def promoted(heldSeconds: Seq[Double], phase: IdentityModelMetrics.Phase): Unit = promotions :+= (heldSeconds -> phase)
  var bounds = Seq.empty[Seq[Double]]
  override def bounded(heldSeconds: Seq[Double]): Unit = bounds :+= heldSeconds
  var retention = Seq.empty[(Int, Int, Int)]
  override def retention(present: Int, kept: Int, departed: Int): Unit = retention :+= ((present, kept, departed))
  var twinsDeleted = Seq.empty[(Int, IdentityModelMetrics.Phase)]
  override def twinsDeleted(count: Int, phase: IdentityModelMetrics.Phase): Unit = twinsDeleted :+= (count -> phase)
}
