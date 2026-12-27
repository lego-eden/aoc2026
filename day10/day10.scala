import scala.collection.mutable.Queue
import scala.util.boundary

object day10 extends Day:

  useExample = false

  type Vec = (Int, Int)
  // extension (a: Vec)
  //   def r = a(0)
  //   def c = a(1)
  //   def +(b: Vec) = (a(0)+b(0), a(1)+b(1))
  //   def -(b: Vec) = (a(0)-b(0), a(1)-b(1))
  //   def unary_- = (0,0)-a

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
    lazy val testDistRobotsToShelter =
      for (robotR, robotC) <- robots yield
        boundary[Long]:
          val queue = Queue((robotR, robotC, 0L))
          var seen = Set((robotR, robotC))
          while queue.nonEmpty do
            val (r, c, d) = queue.dequeue()
            if grid(r)(c) == 'S' then boundary.break(d)
            for
              (dr, dc) <- Seq((-1, 0), (1, 0), (0, -1), (0, 1))
              (newR, newC) = (r+dr, c+dc)
              if !seen((newR, newC)) && grid(newR)(newC) != '#'
            do
              queue.enqueue((newR, newC, d+1))
              seen += ((newR, newC))
          sys.error("no shelter found")
      end for

    def printPaths() =
      val pathColors = Vector(
        Console.RED,
        Console.YELLOW,
        Console.MAGENTA,
        Console.GREEN,
        Console.BLUE,
        Console.CYAN,
        Console.WHITE,
        Console.RED + Console.REVERSED,
        Console.YELLOW + Console.REVERSED,
        Console.MAGENTA + Console.REVERSED,
        Console.GREEN + Console.REVERSED,
        Console.BLUE + Console.REVERSED,
        Console.CYAN + Console.REVERSED,
        Console.WHITE + Console.REVERSED,
      )
      val paths = 
        for robot <- robots.indices yield boundary:
          val (robotR, robotC) = robots(robot)
          val queue = Queue((robotR, robotC, Vector.empty[Vec]))
          var seen = Set((robotR, robotC))
          while queue.nonEmpty do
            val (r, c, path) = queue.dequeue()
            if grid(r)(c) == 'S' then boundary.break(path)
            for
              (dr, dc) <- Seq((-1, 0), (1, 0), (0, -1), (0, 1))
              (newR, newC) = (r+dr, c+dc)
              if !seen((newR, newC)) && grid(newR)(newC) != '#'
            do
              queue.enqueue((newR, newC, path :+ ((dr, dc))))
              seen += ((newR, newC))
          sys.error("no shelter found")
        end for
      val reset = Console.RESET
      val black = Console.BLACK
      val initial = grid.map(_.map(c => s"$black$c$reset"))
      println(
        paths.zip(robots)
        .zip(pathColors)
        .foldLeft(initial):
          case (acc, ((path, (robotR, robotC)), col)) =>
            val positions = path.scanLeft((robotR, robotC)):
              case ((accR, accC), (dr, dc)) => (accR+dr, accC+dc)
            val dirStrings = path.init.map: // do not include the final direction because that is the shelter
              case (-1,  0) => "^"
              case ( 1,  0) => "v"
              case ( 0, -1) => "<"
              case ( 0,  1) => ">"
              case _ => sys.error("unreachable")
            val strings = ("@" +: dirStrings :+ "S").map(s => s"$col$s$reset")
            positions.zip(strings).foldLeft(acc):
              case (innerAcc, ((r, c), s)) =>
                innerAcc.updated(r, innerAcc(r).updated(c, s))
        .map(_.mkString)
        .mkString("\n")
      )
      println(s"path lengths: ${paths.zip(pathColors).map((p, c) => s"$c${p.size}$reset").mkString(", ")}\n")
    end printPaths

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
      .map(_.testDistRobotsToShelter.sum)
      .product

  override def partTwo(lines: IndexedSeq[String]) = 0L

end day10
