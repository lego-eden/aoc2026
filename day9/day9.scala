object day9 extends Day:

  useExample = false

  type Vec = (Int, Int)
  type Grid = IndexedSeq[IndexedSeq[Char]]

  val (up, down, left, right) = ((-1, 0), (1, 0), (0, -1), (0, 1))
  val dirs = Seq(up, down, left, right)
  val dirIndex = dirs.zipWithIndex.toMap
  val connSets = Map(
    up    -> Set('|', 'F', '7'),
    down  -> Set('|', 'L', 'J'),
    left  -> Set('-', 'F', 'L'),
    right -> Set('-', '7', 'J'),
  )
  val blockSets = Map(
    up -> Set('-', 'L', 'J'),
    down -> Set('-', 'F', '7'),
    left -> Set('|', '7', 'J'),
    right -> Set('|', 'F', 'L'),
  )

  import Conn.*
  enum Conn:
    case Allow, Block, Unknown
    lazy val possible = this match
      case Allow | Unknown => true
      case Block => false

  def posFactor(r: Int, c: Int): Long =
    1L + r.toLong + c.toLong * 1000L

  def connsToChar(dirs: Seq[Conn]): Char = dirs match
    case Seq(Allow, Allow, _, _) | Seq(_, _, Block, Block) => '|'
    case Seq(_, _, Allow, Allow) | Seq(Block, Block, _, _) => '-'
    case Seq(Allow, _, Allow, _) | Seq(_, Block, _, Block) => 'J'
    case Seq(Allow, _, _, Allow) | Seq(_, Block, Block, _) => 'L'
    case Seq(_, Allow, Allow, _) | Seq(Block, _, _, Block) => '7'
    case Seq(_, Allow, _, Allow) | Seq(Block, _, Block, _) => 'F'
    case _ => '.'

  extension (cell: Char)
    def baseCost: Long = cell match
      case '.' | '#' => 0
      case '|' => 2
      case '-' => 3
      case 'F' => 5
      case '7' => 7
      case 'L' => 11
      case 'J' => 13

  extension (grid: Grid)
    def conn(r: Int, c: Int)(rOffset: Int, cOffset: Int): Conn =
      val cell = grid.seg(r+rOffset, c+cOffset)
      if cell == '#' then Block
      else if connSets(rOffset, cOffset)(cell) then Allow
      else if blockSets(rOffset, cOffset)(cell) then Block
      else Unknown

    def conns(r: Int, c: Int): Seq[Conn] = dirs.map(grid.conn(r, c))
      
    def seg(r: Int, c: Int): Char =
      grid.lift(r).flatMap(_.lift(c)).getOrElse('#')

    def set(r: Int, c: Int)(cell: Char): Grid =
      grid.updated(r, grid(r).updated(c, cell))

    def fixKnownTiles: Grid =
      grid.indices.map: r =>
        grid(0).indices.map: c =>
          if grid(r)(c) == '.' then
            connsToChar(grid.conns(r, c))
          else
            grid(r)(c)

    def fixAll =
      Iterator
        .iterate(grid)(_.fixKnownTiles)
        // .tapEach(line =>
        //   line.foreach(line => println(line.mkString))
        //   println()
        // )
        .sliding(2)
        .collectFirst:
          case Seq(prev, latest) if prev == latest => latest
        .get
      
    def cost: Long =
      grid.indices.flatMap: r =>
        grid(0).indices.map: c =>
          grid(r)(c).baseCost * posFactor(r, c)
      .sum

    def unobstructed = grid.flatten.count(_ != '#')
    def unknown = grid.flatten.count(_ == '.')

    def coords = for r <- grid.indices; c <- grid.head.indices yield (r, c)

    def solve =
      val startCoord = grid.coords.find((r, c) => grid(r)(c) != '#' && grid(r)(c) != '.').get
      grid.solveHelper(startCoord, Set(startCoord), grid.unobstructed).get

    def solveHelper(at: Vec, seen: Set[Vec], unobstructed: Int): Option[Grid] =
      // println()
      // grid.foreach(row => println(row.mkString))
      // println(grid.unknown)
      lazy val (row, col) = at
      lazy val neighbors =
        for
          (dr, dc) <- dirs
          if grid.conn(row, col)(dr, dc).possible
          (r, c) = (row+dr, col+dc)
          if !(seen contains (r, c)) && grid.seg(r, c) != '#'
        yield
          (r, c)

      if neighbors.isEmpty && (seen.size+1) == unobstructed then
        Some(grid.set(row, col)(connsToChar(grid.conns(row, col))))
      else if neighbors.isEmpty then
        None
      else
        neighbors.iterator.map((r, c) =>
          val dir = (r-row, c-col)
          val newChar = connsToChar(grid.conns(row, col).updated(dirIndex(dir), Allow))
          // assert(newChar != '.' && newChar != '#')
          grid.set(row, col)(newChar).fixAll.solveHelper((r, c), seen + at, unobstructed)
        ).collectFirst:
          case Some(solution) => solution
    end solveHelper
    
  end extension

  override def partOne(lines: IndexedSeq[String]) =
    lines.map(_.toIndexedSeq).fixAll.cost

  override def partTwo(lines: IndexedSeq[String]) =
    lines.map(_.toIndexedSeq).fixAll.solve.cost

end day9

