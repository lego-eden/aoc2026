import scala.collection.mutable.Queue
import scala.util.boundary

object day10 extends Day:

  useExample = false

  type Vec = (Int, Int)
  extension (a: Vec)
    def +(b: Vec) = (a(0)+b(0), a(1)+b(1))

  extension [A, CC[+a] <: Iterable[a] & collection.IterableOps[a, CC, CC[a]]](xs: CC[A])
    def split(pred: A => Boolean): IndexedSeq[CC[A]] =
      @annotation.tailrec
      def splitHelper(segments: IndexedSeq[CC[A]], remaining: CC[A]): IndexedSeq[CC[A]] =
        val (segment, rest) = remaining.span(x => !pred(x))
        val newSegments = segments :+ segment
        if rest.isEmpty
        then newSegments
        else splitHelper(newSegments, rest.tail)
      splitHelper(IndexedSeq.empty, xs)

  class Grid(val grid: Vector[Vector[Char]], val robots: Vector[Vec]):
    def apply(pos: Vec) = grid(pos(0))(pos(1))

    lazy val distRobotsToShelter =
      for robot <- robots yield
        boundary[Long]:
          val queue = Queue((robot, 0L))
          var seen = Set(robot)
          while queue.nonEmpty do
            val (pos, d) = queue.dequeue()
            if apply(pos) == 'S' then boundary.break(d)
            for
              dir <- Seq((-1, 0), (1, 0), (0, -1), (0, 1))
              newPos = pos+dir
              if !seen(newPos) && apply(newPos) != '#'
            do
              queue.enqueue((newPos, d+1))
              seen += newPos
          sys.error("no shelter found")
      end for

    override def toString = grid.map(_.mkString).mkString("\n")

  object Grid:
    def parse(lines: IndexedSeq[String]): Grid =
      val robots =
        lines.indices
          .map(r => lines(r).indices.map(c => (r, c)))
          .flatten
          .foldLeft(Vector.empty[Vec]):
            case (acc, (r, c)) if lines(r)(c) == '@' => acc :+ (r, c)
            case (acc, _) => acc
      Grid(lines.map(_.toVector).toVector, robots)

  override def partOne(lines: IndexedSeq[String]) =
    lines.split(_.isEmpty)
      .map(Grid.parse)
      .map(_.distRobotsToShelter.sum)
      .product

  override def partTwo(lines: IndexedSeq[String]) = 0L

end day10
