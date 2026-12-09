import scala.collection.mutable.Queue
import scala.collection.mutable.HashMap as MutMap

object day6 extends Day:
  
  useExample = false

  type Vec = (Int, Int)
  extension (a: Vec)
    def x = a(0)
    def y = a(1)
    def +(b: Vec) = (a.x + b.x, a.y + b.y)
    def -(b: Vec) = (a.x - b.x, a.y - b.y)

  type Graph = Map[Int, Set[Int]]
  extension (g: Graph)
    def withDirectedEdge(a: Int, b: Int) = 
      g.updated(a, g.getOrElse(a, Set.empty) + b)

    def withEdge(a: Int, b: Int) =
      g.withDirectedEdge(a, b)
        .withDirectedEdge(b, a)

    def corners = g.filter((_, e) => e.size == 2).map((id, _) => id).toSet

    def distancesFrom(a: Int*): Map[Int, Int] =
      val initial = a.map((_, 0))
      val q = Queue.from(initial)
      val dist = MutMap.from(initial)
      while q.nonEmpty do
        val (id, d) = q.dequeue()
        g(id).filter(!dist.contains(_)).foreach(n =>
          q.enqueue((n, d+1))
          dist(n) = d+1
        )
      dist.toMap
      
    def distances: Map[Int, Int] = distancesFrom(g.corners.toSeq*)

    def localCoords: Map[Int, Vec] =
      val corners = g.corners.toVector
      val bottomLeft = corners.head
      val distBottomLeft = g.distancesFrom(bottomLeft)
      val bottomLeftAdj = corners.tail.sortBy(distBottomLeft.apply).init
      val bottomRight = bottomLeftAdj(0)
      val topLeft = bottomLeftAdj(1)
      val distBottomRight = g.distancesFrom(bottomRight)
      val distTopLeft = g.distancesFrom(topLeft)
      g.keys.foldLeft(Map.empty[Int, Vec])((acc, a) =>
        val x = (distBottomLeft(a) - distBottomRight(a)) / 2
        val y = (distBottomLeft(a) - distTopLeft(a)) / 2
        acc.updated(a, (x, y))
      )
    end localCoords

    def globalCoords: Int => Vec =
      val localCoords = g.localCoords
      val diff12 = localCoords(2) - localCoords(1)
      val diff13 = localCoords(3) - localCoords(1)
      val coordinateShiftFuncs: Vector[Vec => Vec] = Vector(
        (x, y) => ( x,  y),
        (x, y) => (-x,  y),
        (x, y) => ( x, -y),
        (x, y) => (-x, -y),
        (x, y) => ( y,  x),
        (x, y) => ( y, -x),
        (x, y) => (-y,  x),
        (x, y) => (-y, -x),
      )
      val coordinateShift: Vec => Vec =
        coordinateShiftFuncs.find(f =>
          lightPosition(1) + f(diff12) == lightPosition(2) &&
          lightPosition(1) + f(diff13) == lightPosition(3)
        ).get

      (i => (lightPosition(1) + coordinateShift(localCoords(i) - localCoords(1))))
    end globalCoords

  end extension

  def parse(lines: IndexedSeq[String]): Graph =
    lines.foldLeft(Map.empty[Int, Set[Int]]):
      case (acc, s"$id-$adj") =>
        adj.split(",")
          .foldLeft(acc)((newAcc, next) =>
            newAcc.withEdge(next.toInt, id.toInt)
          )
      case (_, line) => sys.error(s"malformatted line: $line")

  lazy val target = if useExample then 7 else 2026

  lazy val lightPositions =
    if useExample
    then IArray((11, 20), (10, 22), (12, 20))
    else IArray((47, 30), (29, 59), (56, 35))

  def lightPosition(i: Int): (Int, Int) = lightPositions(i-1)
  
  override def partOne(lines: IndexedSeq[String]): Long =
    parse(lines).distances.maxBy((_, d) => d).apply(0)

  override def partTwo(lines: IndexedSeq[String]): (Int, Int) =
    parse(lines).globalCoords(target)

end day6
