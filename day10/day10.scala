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
    def successor(pos: Vec, dir: Vec): Vec =
      val newPos = pos + dir
      if apply(newPos) != '#'
      then newPos
      else pos

    def predecessor(pos: Vec, dir: Vec): Vector[Vec] =
      (
        Option.when(apply(pos+dir) == '#')(pos)
        ++ Option.when(apply(pos-dir) != '#')(pos-dir)
      ).toVector

    def predecessors(positions: Vector[Vec], dir: Vec): Vector[Vector[Vec]] =
      positions.map(predecessor(_, dir))
        .foldLeft(Vector(Vector.empty[Vec])): (acc, choices) =>
          for 
            posSoFar <- acc
            pos <- choices
          yield
            posSoFar :+ pos
    
    lazy val distRobotsBroadcast: Long =
      import Grid.Origin.*
      val queue = Queue((robots, Robot), (shelters, Shelter))
      var seen = Map(
        robots   -> (0L, Robot),
        shelters -> (0L, Shelter),
      )
      val initialPositions = Map(Robot -> robots, Shelter -> shelters)

      boundary[Long]:
        while true do
          val (positions, orig) = queue.dequeue()
          val d = seen(positions)(0)
          for
            dir <- dirs
            candidates = orig match
              case Robot => Vector(positions.map(successor(_, dir)))
              case Shelter => predecessors(positions, dir)
            newPos <- candidates
          do
            seen.get(newPos) match
              case Some((_, `orig`)) => ()
              case Some((dOther, _)) => boundary.break(d+dOther+1)
              case None =>
                queue.enqueue((newPos, orig))
                seen += newPos -> (d+1, orig)
        sys.error("no shelters found")
    
    override def toString = grid.map(_.mkString).mkString("\n")

  object Grid:
  
    enum Origin:
      case Robot, Shelter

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
      .product

end day10
