import scala.collection.mutable.Queue
import scala.util.boundary

object day10 extends Day:

  useExample = true

  type Vec = (Int, Int)
  extension (a: Vec)
    def +(b: Vec) = (a(0)+b(0), a(1)+b(1))
    def -(b: Vec) = (a(0)-b(0), a(1)-b(1))
    def unary_- = (-a(0), -a(1))

  val (up, down, left, right) = ((-1, 0), (1, 0), (0, -1), (0, 1))
  val dirs = Vector(up, down, left, right)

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

  case class Grid(grid: Vector[Vector[Char]], robots: Vector[Vec], shelters: Vector[Vec]):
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
              dir <- dirs
              newPos = pos+dir
              if !seen(newPos) && apply(newPos) != '#'
            do
              queue.enqueue((newPos, d+1))
              seen += newPos
          sys.error("no shelter found")
      end for

    // pos must be valid
    def tryMove(pos: Vec, dir: Vec): Vec =
      val newPos = pos + dir
      if apply(newPos) != '#'
      then newPos
      else pos

    lazy val distRobotsBroadcast =
      boundary[Long]:
        val queue = Queue((robots, 0L))
        var seen = Set(robots)
        while queue.nonEmpty do
          val (positions, d) = queue.dequeue()
          // pathDebug(d)
          // Console.in.readLine()
          if positions.forall(pos => apply(pos) == 'S') then
            boundary.break(d)
          for
            dir <- dirs
            newPos = positions.map(tryMove(_, dir))
            if !seen(newPos)
          do
            // println(s"adding $newPos")
            queue.enqueue((newPos, d+1L))
            seen += newPos
        sys.error("no shelters found")

    override def toString = grid.map(_.mkString).mkString("\n")

  object Grid:

    def parse(lines: IndexedSeq[String]): Grid =
      val (robots, shelters) =
        lines.indices
          .map(r => lines(r).indices.map(c => (r, c)))
          .flatten
          .foldLeft((Vector.empty[Vec], Vector.empty[Vec])):
            case ((rbts, shtrs), (r, c)) if lines(r)(c) == '@' => (rbts :+ (r, c), shtrs)
            case ((rbts, shtrs), (r, c)) if lines(r)(c) == 'S' => (rbts, shtrs :+ (r, c))
            case (acc, _) => acc
      Grid(lines.map(_.toVector).toVector, robots, shelters)

  override def partOne(lines: IndexedSeq[String]) =
    lines.split(_.isEmpty)
      .map(Grid.parse)
      .map(_.distRobotsToShelter.sum)
      .product

  override def partTwo(lines: IndexedSeq[String]) =
    lines.split(_.isEmpty)
      .map(Grid.parse)
      .map(_.distRobotsBroadcast)

end day10
