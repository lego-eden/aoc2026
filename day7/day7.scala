object day7 extends Day:
  
  useExample = false

  type Vec = (Int, Int)
  extension (a: Vec)
    def x = a(0)
    def y = a(1)
    def +(b: Vec) = (a.x + b.x, a.y + b.y)
    def -(b: Vec) = (a.x - b.x, a.y - b.y)
    def /(s: Int) = (a.x / s, a.y / s)
    def *(s: Int) = (a.x * s, a.y * s)

  import Expr.*
  enum Expr:
    case At(u: Vec)
    case From(u: Vec, from: String)
    case Between(a: String, b: String)

    def eval(env: Map[String, Expr]): Vec = this match
      case At(u) => u
      case From(u, from) => from.eval(env) + u
      case Between(a, b) => (a.eval(env) + b.eval(env)) / 2

  extension (s: String)
    def eval(env: Map[String, Expr]) = env(s).eval(env)

  def parse(lines: IndexedSeq[String]): Map[String, Expr] =
    lines.foldLeft(Map.empty[String, Expr]):
      case (acc, s"$id is at $x,$y") =>
        acc.updated(id, At(x.toInt, y.toInt))
      case (acc, s"$id is $x,$y from $from") =>
        acc.updated(id, From((x.toInt, y.toInt), from))
      case (acc, s"$id is between $a and $b") =>
        acc.updated(id, Between(a, b))

  override def partOne(lines: IndexedSeq[String]): (Int, Int) =
    "SHOVEL".eval(parse(lines))

  override def partTwo(lines: IndexedSeq[String]): Long = 0L

end day7
