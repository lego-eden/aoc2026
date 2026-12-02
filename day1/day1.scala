object day1 extends Day:
  useExample = false

  def partOne(lines: IndexedSeq[String]): Long =
    lines.map(_.toInt)
      .groupBy(x => x)
      .toVector
      .sortBy((_, v) => v.size)
      .takeRight(3)
      .map((k, _) => k)
      .product

  def partTwo(lines: IndexedSeq[String]): Long =
    lines.map(_.toInt)
      .groupBy(x => x)
      .toVector
      .sortBy((_, v) => v.size)
      .take(3)
      .map((k, _) => k)
      .product

end day1
