object day9 extends Day:

  useExample = false

  val (up, down, left, right) = ((-1, 0), (1, 0), (0, -1), (0, 1))
  val dirs = Seq(up, down, left, right)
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

  def posFactor(r: Int, c: Int): Long =
    1L + r.toLong + c.toLong * 1000L

  extension (cell: Char)
    def baseCost: Long = cell match
      case '.' | '#' => 0
      case '|' => 2
      case '-' => 3
      case 'F' => 5
      case '7' => 7
      case 'L' => 11
      case 'J' => 13

  extension (grid: IndexedSeq[IndexedSeq[Char]])
    def conn(r: Int, c: Int)(rOffset: Int, cOffset: Int): Conn =
      val cell = grid.seg(r+rOffset, c+cOffset)
      if cell == '#' then Block
      else if connSets(rOffset, cOffset)(cell) then Allow
      else if blockSets(rOffset, cOffset)(cell) then Block
      else Unknown

    def seg(r: Int, c: Int): Char =
      grid.lift(r).flatMap(_.lift(c)).getOrElse('#')

    def fixKnownTiles: IndexedSeq[IndexedSeq[Char]] =
      grid.indices.map: r =>
        grid(0).indices.map: c =>
          if grid(r)(c) == '.' then
            dirs.map(grid.conn(r, c)) match
              case Seq(Allow, Allow, _, _) | Seq(_, _, Block, Block) => '|'
              case Seq(_, _, Allow, Allow) | Seq(Block, Block, _, _) => '-'
              case Seq(Allow, _, Allow, _) | Seq(_, Block, _, Block) => 'J'
              case Seq(Allow, _, _, Allow) | Seq(_, Block, Block, _) => 'L'
              case Seq(_, Allow, Allow, _) | Seq(Block, _, _, Block) => '7'
              case Seq(_, Allow, _, Allow) | Seq(Block, _, Block, _) => 'F'
              case _ => grid(r)(c)
          else
            grid(r)(c)
    end fixKnownTiles

    def fixAll =
      Iterator
        .iterate(grid)(_.fixKnownTiles)
        .tapEach(line =>
          line.foreach(line => println(line.mkString))
          println()
        )
        .sliding(2)
        .collectFirst:
          case Seq(prev, latest) if prev == latest => latest
        .get
      
      
    def cost: Long =
      grid.indices.flatMap: r =>
        grid(0).indices.map: c =>
          grid(r)(c).baseCost * posFactor(r, c)
      .sum
    
  end extension

  override def partOne(lines: IndexedSeq[String]) =
    lines.map(_.toIndexedSeq).fixAll.cost

  override def partTwo(lines: IndexedSeq[String]) = 0L

end day9

