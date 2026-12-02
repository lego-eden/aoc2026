object day1 extends Day:
  useExample = false

  def sortedIDs(lines: IndexedSeq[String]) = 
    lines.map(_.toInt)
      .groupBy(x => x)
      .toVector
      .sortBy((_, v) => v.size)
      .map((k, _) => k)

  def partOne(lines: IndexedSeq[String]): Long =
      sortedIDs(lines).takeRight(3).product

  def partTwo(lines: IndexedSeq[String]): Long =
      sortedIDs(lines).take(3).product

end day1
