import scala.annotation.tailrec

object day8 extends Day:

  useExample = false

  extension (seed: String)
    def n(x: Double) = (-0.5 + math.sqrt(0.25 + 2.0*(x-seed.length))).floor
    def lenOf(n: Double) = seed.length + (n * (n+1.0))/2.0
    @tailrec
    def initialIndex(x: Double): Int =
      if x < seed.length then x.toInt
      else
        val n = seed.n(x)+1.0 
        val localIndex = x - seed.lenOf(n-1)
        val globalLookupIndex = 2.0*n-2.0-localIndex
        seed.initialIndex(globalLookupIndex)
  end extension

  def parse(lines: Seq[String]) =
    lines match
      case Seq(
          s"Seed: $seed",
          s"Password start: $start",
          s"Password length: $length"
        ) => (seed, start.toInt, length.toInt)
      case _ => sys.error("unexpected input")

  def solveFor(lines: IndexedSeq[String], offset: Double): String =
    val (seed, start, length) = parse(lines)
    ((start-1) until (start-1+length))
      .map(i => seed(seed.initialIndex(i+offset)))
      .mkString

  override def partOne(lines: IndexedSeq[String]) = solveFor(lines, 0.0)

  override def partTwo(lines: IndexedSeq[String]) = solveFor(lines, 1.0E14)

end day8

