import scala.collection.mutable.Stack

object day9 extends Day:

  useExample = true

  type Vec = (Int, Int)
  extension (a: Vec)
    def +(b: Vec) = (a(0)+b(0), a(1)+b(1))
    def -(b: Vec) = (a(0)-b(0), a(1)-b(1))
    def unary_- = (0,0)-a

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
  val charDirs = Map(
    '-' -> Seq(left, right),
    '|' -> Seq(up,   down),
    'J' -> Seq(up,   left),
    'L' -> Seq(up,   right),
    '7' -> Seq(down, left),
    'F' -> Seq(down, right)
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
      println(grid.map(_.mkString).mkString("\n"))
      println()
      val startCoord = grid.coords.find((r, c) => !Set('#', '.').contains(grid(r)(c)) && grid(r)(c) != '.').get
      grid.solveHelper(startCoord).get

    def neighbors(at: Vec): Seq[Vec] =
      val (row, col) = at
      for
        (dr, dc) <- dirs
        if grid.conn(row, col)(dr, dc).possible
        (r, c) = (row+dr, col+dc)
        if grid.seg(r, c) != '#'
      yield
        (dr, dc)

    def definedConns(at: Vec): Option[Seq[Vec]] =
      val (row, col) = at
      charDirs.get(grid(row)(col))
    
    // grab established connections first, or else all the neighbors
    def possibleConns(at: Vec): Seq[Vec] =
      grid.definedConns(at).getOrElse(grid.neighbors(at))

    def solveHelper(start: (r: Int, c: Int)): Option[Grid] =
      var pos: (r: Int, c: Int) = start
      val startConns = grid.possibleConns(start)
      val dirStack = Stack(Seq(startConns(0)))
      val dirGrid: Array[Array[Option[Vec]]] = Array.fill(grid.size, grid.head.size)(None)
      dirGrid(start.r)(start.c) = Some(-startConns(1))

      def posDir = dirGrid(pos.r)(pos.c)
      def backtrack(): Unit =
        val dir = posDir.get
        dirGrid(pos.r)(pos.c) = None
        pos -= dir
        dirStack.pop(): Unit

      def printDirGrid(): Unit =
        val dirMap = Map(
          up    -> '^',
          down  -> 'v',
          left  -> '<',
          right -> '>',
        )
        for row <- dirGrid do
          for cell <- row do
            cell match
              case Some(dir) => print(dirMap(dir))
              case None => print(' ')
          println()

      println(s"unobstructed=$unobstructed")
      var loop = true
      while loop do
        println(s"\npos=$pos, dirStack=$dirStack")
        printDirGrid()
        dirStack.pop() match
          case Seq(dir, rest*) =>
            println(s"going direction $dir; rest=$rest")
            dirStack.push(rest)
            pos += dir
            posDir match
              // we have been here before, must be either done or backtrack
              case Some(_) if pos == start =>
                println(s"reached the end!")
                loop = false
              case Some(_) =>
                println(s"already been here, but this is not a complete loop, backtracking...")
                backtrack()
              case None => // a new tile we have not visited
                dirGrid(pos.r)(pos.c) = Some(dir)
                val possibleConns = grid.possibleConns(pos).filter((dr, dc) =>
                  dirGrid(pos.r+dr)(pos.c+dc).isEmpty
                )
                println(s"arrived at a new tile $pos, pushing $possibleConns")
                dirStack.push(possibleConns)
          case Seq() =>
            // no more directions to explore, backtrack
            println(s"no more directions to try, backtracking...")
            backtrack()
      end while

      printDirGrid()

      // now we have all the directions, make the final board
      val finalGrid: Array[Array[Char]] = grid.map(_.toArray).toArray
      None
    end solveHelper
    
  end extension

  override def partOne(lines: IndexedSeq[String]) =
    lines.map(_.toIndexedSeq).fixAll.cost

  override def partTwo(lines: IndexedSeq[String]) =
    lines.map(_.toIndexedSeq).fixAll.solve.cost

end day9

