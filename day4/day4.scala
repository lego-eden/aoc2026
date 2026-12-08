object day4 extends Day:

  useExample = false

  def minInstructions(s: String): Long =
    val charSetsIterator = (1 to s.length).map: i =>
        s.grouped(i).foldLeft(
          Vector.fill(i)(Set.empty[Char])
        ): (charSets, grp) =>
          grp.zipWithIndex.foldLeft(charSets):
            case (newCharSets, (char, i)) if char != '?' =>
              newCharSets.updated(i, newCharSets(i) + char)
            case (newCharSets, _) =>
              newCharSets
    val charSets = charSetsIterator
      .find(charSets => charSets.forall(_.size <= 1))
      .get
    charSets.size
  end minInstructions

  def partOne(lines: IndexedSeq[String]): Long =
    lines.map(minInstructions).sum

  def partTwo(lines: IndexedSeq[String]): Long =
    minInstructions(lines.mkString)

end day4

