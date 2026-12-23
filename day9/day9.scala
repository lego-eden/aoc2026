object day9 extends Day:

  useExample = false

  type Vec = (Int, Int)
  extension (a: Vec)
    def +(b: Vec) = (a(0)+b(0), a(1)+b(1))
    def -(b: Vec) = (a(0)-b(0), a(1)-b(1))
    def unary_- = (0,0)-a

  import Dir.{Up, Down, Left, Right}
  enum Dir:
    case Up, Down, Left, Right
    lazy val vec = this match
      case Up    => (-1,  0)
      case Down  => ( 1,  0)
      case Left  => ( 0, -1)
      case Right => ( 0,  1)

    lazy val flip = this match
      case Up => Down
      case Down => Up
      case Left => Right
      case Right => Left

  object Dir:
    inline def iter = values.iterator
    lazy val all: Set[Dir] = iter.toSet
    lazy val exists = Map(
      '#' -> Set.empty,
      '|' -> Set(Up, Down),
      '-' -> Set(Left, Right),
      'L' -> Set(Up, Right),
      'J' -> Set(Up, Left),
      'F' -> Set(Down, Right),
      '7' -> Set(Down, Left),
    )
    lazy val blocked = exists.map((c, dirs) => c -> (all -- dirs))

  enum Conn:
    case Exists, Blocked, Unknown
    def compatible(other: Conn): Boolean =
      this == other || this == Unknown || other == Unknown

    override def toString = this match
      case Exists  => "o"
      case Blocked => "x"
      case Unknown => "?"

  case class Cell(dirs: Map[Dir, Conn]):

    def apply(dir: Dir): Conn = dirs(dir)

    def set(dir: Dir, conn: Conn) =
      Cell(dirs.updated(dir, conn))

    // incoming "towards the right" means "from the left"
    // used by another cell to say i want to block the cell in "towards" direction
    def incoming(towards: Dir, conn: Conn): Cell =
      set(towards.flip, conn)

    def compatible(unknownDirs: Map[Dir, Conn]): Boolean =
      Dir.all.forall(dir => dirs(dir).compatible(unknownDirs(dir)))

    lazy val possible =
      if this == Cell.wall then
        Set(Cell.wall)
      else
        Cell.all.filter(_.compatible(dirs))

    lazy val isUnknown = dirs.values.exists(_ == Conn.Unknown)

    override def toString =
      val u = dirs(Up).toString
      val l = dirs(Left).toString
      val r = dirs(Right).toString
      val d = dirs(Down).toString
      val n = possible.size
      val color = Console.REVERSED
      val reset = Console.RESET
      s"""$color $u $reset
         |$color$l$n$r$reset
         |$color $d $reset""".stripMargin

    lazy val toChar = Cell.cellToChar.getOrElse(this, '.')
    lazy val baseCost: Long = toChar match
      case '.' | '#' => 0
      case '|' => 2
      case '-' => 3
      case 'F' => 5
      case '7' => 7
      case 'L' => 11
      case 'J' => 13

  object Cell:
    lazy val allMap = "|-JLF7".iterator.map(char => char -> from(char)).toMap
    lazy val all = allMap.values.toSet
    lazy val cellToChar = allMap.map(_.swap) + (from('#') -> '#')
    lazy val empty = Cell(
      Dir.iter.map(_ -> Conn.Unknown).toMap
    )
    lazy val wall = Cell(
      Dir.iter.map(_ -> Conn.Blocked).toMap
    )
    def from(char: Char): Cell =
      def v(dir: Dir) = if Dir.exists(char)(dir) then Conn.Exists else Conn.Blocked
      if char == '.' then empty
      else Cell(Dir.iter.map(dir => dir -> v(dir)).toMap)
  end Cell

  case class Grid(grid: IndexedSeq[IndexedSeq[Cell]]):
    def apply(at: Vec): Cell =
      val (row, col) = at
      grid.lift(row).flatMap(_.lift(col)).getOrElse(Cell.wall)

    def setRaw(at: Vec, cell: Cell) =
      val (row, col) = at
      Grid(grid.updated(row, grid(row).updated(col, cell)))

    def contains(at: Vec): Boolean =
      val (row, col) = at
      grid.indices.contains(row) && grid.head.indices.contains(col)

    def set(at: Vec, cell: Cell) = 
      setRaw(at, cell)

    def indices =
      for
        r <- grid.indices
        c <- grid.head.indices
      yield
        (r, c)

    lazy val repair =
      indices.filter(at => apply(at).isUnknown).foldLeft(this): (newGrid, at) =>
        val cell = newGrid(at)
        val newCell = Dir.all
          .filter(dir => cell(dir) == Conn.Unknown)
          .foldLeft(cell): (acc, dir) =>
            val other = newGrid(at+dir.vec)
            val conn = other(dir.flip)
            if conn != Conn.Unknown then
              acc.incoming(dir.flip, conn)
            else
              acc
        val collapsed =
          if newCell.possible.size == 1
          then newCell.possible.head
          else newCell
        newGrid.set(at, collapsed)
    end repair

    lazy val repairAll =
      var newGrid = this
      while newGrid != newGrid.repair do
        newGrid = newGrid.repair
      newGrid

    lazy val minAt = indices.filter(at => apply(at).isUnknown).minByOption(at => apply(at).possible.size)
    lazy val hasError = grid.flatten.exists(_.possible.size == 0)
    
    def neighbors(at: Vec, except: Set[Vec] = Set.empty): Set[Vec] =
      val cell = apply(at)
      Dir.iter
        .filter(dir => cell(dir) == Conn.Exists)
        .map(dir => at+dir.vec)
        .filter(pos => !except(pos))
        .toSet

    def connectedCells(at: Vec): (loop: Boolean, connected: Set[Vec]) =
      val atNbrs = neighbors(at)
      if atNbrs.isEmpty then (false, Set(at))
      else
        var pos = atNbrs.head
        var connected = Set(at, pos)
        var nbrs: Set[Vec] = Set.empty
        while {
          nbrs = neighbors(pos, connected)
          nbrs.nonEmpty
        } do
          connected ++= nbrs
          pos = nbrs.head
        if connected.size >= 4 && neighbors(pos).contains(at) then
          (true, connected)
        else
          (false, connected)

    lazy val unobstructed: Int = grid.flatten.count(_ != Cell.wall)

    lazy val hasLoops: Boolean =
      val (result, connected) = indices.foldLeft((false, Set.empty[Vec])):
        case ((true, seen), _) =>
          (true, seen)
        case ((false, seen), pos) if seen(pos) =>
          (false, seen)
        case ((false, seen), pos) =>
          val (loop, connected) = connectedCells(pos)
          (loop && connected.size < unobstructed, seen ++ connected)
      result

    def guesses(at: Vec) =
      apply(at).possible.iterator.map(cell => set(minAt.get, cell).repairAll)

    def fillInSpaces: Iterator[Grid] =
      minAt match
        case Some(at) => guesses(at).filter(g => !g.hasError && !g.hasLoops).flatMap(_.fillInSpaces).distinct
        case None => Iterator.single(this)

    lazy val cost: Long =
      indices.map((r, c) =>
        apply(r, c).baseCost * (1+r+c*1000)
      ).sum

    def debug: Unit =
      val str: String = grid.flatMap(row => row.map(cell => cell.toString.split("\n"))
        .foldLeft(IndexedSeq.fill(3)("")): (acc, next) =>
          acc.zip(next).map((line, item) => s"$line$item ")
        :+ ""
      ).mkString("\n")
      println(str)

    override def toString =
      grid.map(_.map(_.toChar).mkString).mkString("\n")

  object Grid:
    def empty(rows: Int, cols: Int) =
      Grid(IndexedSeq.fill(rows, cols)(Cell.empty))

    def parse(lines: IndexedSeq[String]) =
      Grid(lines.map(_.map(Cell.from)))

  override def partOne(lines: IndexedSeq[String]) =
    Grid.parse(lines).repairAll.cost

  override def partTwo(lines: IndexedSeq[String]) =
    Grid.parse(lines).repairAll.fillInSpaces.next().cost

end day9

