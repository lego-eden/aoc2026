import scala.collection.mutable.Map as MutMap

object day2 extends Day:
  useExample = false

  val waypointSeq = "roygbv"
  val waypointIndex = waypointSeq.zipWithIndex.toMap

  extension (a: Char) def distanceTo(b: Char): Int =
    val (ia, ib) = (waypointIndex(a), waypointIndex(b))
    if ia < ib then ib - ia
    else waypointSeq.size + ib - ia

  def partOne(lines: IndexedSeq[String]): Long =
    lines.head.foldLeft(0): (i, next) =>
      val c = waypointSeq(i % waypointSeq.size)
      i + c.distanceTo(next)

  def partTwo(lines: IndexedSeq[String]): Long =
    val program =
      lines.head
        .groupBy(x => x)
        .map((k, vs) => (k, vs.size))
        .to(MutMap)

    def next(c: Char) =
      program.filter((_, v) => v > 0).maxByOption((k, _) => c.distanceTo(k)) match
        case Some((k, v)) =>
          program(k) = v-1
          Some(k)
        case None => None

    var dist = 0
    def c = waypointSeq(dist % waypointSeq.size)
    var n = next(c)
    while n.nonEmpty do
      dist += c.distanceTo(n.get)
      n = next(c)
    dist
  end partTwo
      

end day2

