import scala.collection.mutable.Set as MutSet

object day3 extends Day:

  useExample = false

  def partOne(lines: IndexedSeq[String]): Long =
    var trees: Long = 0L
    for
      (topLine, topRow) <- lines.zipWithIndex
      (topLeft, topLeftColumn) <- topLine.zipWithIndex
      if topLeft == '#'
      (topRight, topRightColumn) <- topLine.zipWithIndex.drop(topLeftColumn + 1)
      if topRight == '#'
      bottomRow = topRow + topRightColumn - topLeftColumn
      if bottomRow < lines.size
      bottomLine = lines(bottomRow)
      if bottomLine(topLeftColumn) == '#' && bottomLine(topRightColumn) == '#'
    do trees += 1L
    trees

  def partTwo(lines: IndexedSeq[String]): Long =
    var trees: Long = 0L
    val rowRange = lines.indices
    val colRange = lines.head.indices
    for
      (topLeftLine, topLeftRow) <- lines.zipWithIndex
      (topLeft, topLeftColumn) <- topLeftLine.zipWithIndex
      if topLeft == '#'
      (topRightLine, topRightRow) <- lines.zipWithIndex.drop(topLeftRow)
      (topRight, topRightColumn) <- topRightLine.zipWithIndex.drop(
        topLeftColumn + 1
      )
      if topRight == '#'
      yDiff =
        topRightRow - topLeftRow // could be 0 for the same row (like in part 1)
      xDiff =
        topRightColumn - topLeftColumn // must be > 0 to because if on the same column it is just a normal square
      bottomLeftRow = topLeftRow + xDiff
      bottomLeftColumn = topLeftColumn - yDiff
      bottomRightRow = bottomLeftRow + yDiff
      bottomRightColumn = bottomLeftColumn + xDiff
      if rowRange.contains(bottomLeftRow) && colRange.contains(
        bottomLeftColumn
      ) && rowRange.contains(bottomRightRow) && colRange.contains(
        bottomRightColumn
      )
      if lines(bottomLeftRow)(bottomLeftColumn) == '#' && lines(bottomRightRow)(bottomRightColumn) == '#'
    do trees += 1L
    trees

end day3
