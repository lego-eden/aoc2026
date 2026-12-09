import scala.collection.mutable.Queue
import scala.collection.mutable.HashMap as MutMap

object day6 extends Day:
  
  useExample = false

  type Graph = Map[Int, Set[Int]]
  extension (g: Graph)
    def withDirectedEdge(a: Int, b: Int) = 
      g.updated(a, g.getOrElse(a, Set.empty) + b)

    def withEdge(a: Int, b: Int) =
      g.withDirectedEdge(a, b)
        .withDirectedEdge(b, a)

    def corners = g.filter((_, e) => e.size == 2)

    def distances: Map[Int, Int] =
      val cornersWithDist = g.corners.map((id, _) => (id, 0))
      val q = Queue.from(cornersWithDist)
      val dist = MutMap.from(cornersWithDist)
      while q.nonEmpty do
        val (id, d) = q.dequeue()
        g(id).filter(!dist.contains(_)).foreach(n =>
          q.enqueue((n, d+1))
          dist(n) = d+1
        )
      dist.toMap

  def parse(lines: IndexedSeq[String]): Graph =
    lines.foldLeft(Map.empty[Int, Set[Int]]):
      case (acc, s"$id-$adj") =>
        adj.split(",")
          .foldLeft(acc)((newAcc, next) =>
            newAcc.withEdge(next.toInt, id.toInt)
          )
      case (_, line) => sys.error(s"malformatted line: $line")
  
  override def partOne(lines: IndexedSeq[String]): Long =
    parse(lines).distances.maxBy((_, d) => d).apply(0)

  override def partTwo(lines: IndexedSeq[String]): Long = 0L

end day6
