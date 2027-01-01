import scala.collection.mutable.Queue
import scala.util.boundary

object day10 extends Day:

  useExample = true

  type Vec = (Int, Int)
  extension (a: Vec)
    def +(b: Vec) = (a(0)+b(0), a(1)+b(1))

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

    // lazy val distRobotsBroadcast =
    //   boundary[Long]:
    //     val queue = Queue((robots, 0L))
    //     var seen = Set(robots)
    //     while queue.nonEmpty do
    //       val (positions, d) = queue.dequeue()
    //       // println(s"positions: ${positions.mkString(", ")}\ndist: $d\nseen.size: ${seen.size}")
    //       if positions.forall(pos => apply(pos) == 'S') then
    //         boundary.break(d)
    //       for
    //         dir <- dirs
    //         newPos = positions.map(tryMove(_, dir))
    //         if !seen(newPos)
    //       do
    //         // println(s"adding $newPos")
    //         queue.enqueue((newPos, d+1))
    //         seen += newPos
    //     sys.error("no shelters found")
    
    def pathDebug(dirs: Vector[Vec]): Unit =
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
      val reset = Console.RESET
      val black = Console.BLACK
      val initial = grid.map(_.map(c => s"$black$c$reset"))
      println(
        Vector.fill(robots.size)(dirs).zip(robots)
        .zip(pathColors)
        .foldLeft(initial):
          case (acc, ((path, (robotR, robotC)), col)) =>
            val positions = path.scanLeft((robotR, robotC)):
              case (acc, d) => tryMove(acc, d)
            val dirStrings = path.map: // do not include the final direction because that is the shelter
              case (-1,  0) => "^"
              case ( 1,  0) => "v"
              case ( 0, -1) => "<"
              case ( 0,  1) => ">"
              case _ => sys.error("unreachable")
            val strings = ("@" +: dirStrings).map(s => s"$col$s$reset")
            positions.zip(strings).foldLeft(acc):
              case (innerAcc, ((r, c), s)) =>
                innerAcc.updated(r, innerAcc(r).updated(c, s))
        .map(_.mkString)
        .mkString("\n")
      )
      println(s"path length: ${dirs.size}\n")
    end pathDebug

    // lazy val distRobotsBroadcast =
    //   boundary[Vector[Vec]]:
    //     val queue = Queue((robots, Vector.empty[Vec]))
    //     var seen = Set(robots)
    //     while queue.nonEmpty do
    //       val (positions, d) = queue.dequeue()
    //       // pathDebug(d)
    //       // Console.in.readLine()
    //       if positions.forall(pos => apply(pos) == 'S') then
    //         boundary.break(d)
    //       for
    //         dir <- dirs
    //         newPos = positions.map(tryMove(_, dir))
    //         if !seen(newPos)
    //       do
    //         // println(s"adding $newPos")
    //         queue.enqueue((newPos, d :+ dir))
    //         seen += newPos
    //     sys.error("no shelters found")
    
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

  override def partTwo(lines: IndexedSeq[String]) =
    lines.split(_.isEmpty)
      .map(Grid.parse)
      .map(_.distRobotsBroadcast)
    // val grids = lines.split(_.isEmpty).map(Grid.parse)
    // grids(1).distRobotsBroadcast

end day10
