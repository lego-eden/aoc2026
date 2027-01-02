object day11 extends Day:

  useExample = false

  val doInstr: String => Long => Long =
    case s"acc = acc + $num" => _ + num.toLong
    case s"acc = $num - acc" => num.toLong - _

  override def partOne(lines: IndexedSeq[String]) =
    lines.foldLeft(2026L):
      case (acc, s"$instr if acc < $lt") =>
        if acc < lt.toLong then doInstr(instr)(acc) else acc
      case (acc, s"$instr if acc > $gt") =>
        if acc > gt.toLong then doInstr(instr)(acc) else acc
      case (acc, s"$instr") =>
        doInstr(instr)(acc)

  override def partTwo(lines: IndexedSeq[String]) = 0L

end day11

