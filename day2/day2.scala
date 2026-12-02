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
    val programMap = lines.head.groupBy(x => x)
    val newProgram = waypointSeq
      .sortBy(-waypointSeq.head.distanceTo(_))
      .flatMap(programMap.getOrElse(_, ""))
    partOne(Vector(newProgram))

end day2

