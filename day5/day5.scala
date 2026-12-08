import scala.collection.immutable.HashSet
import scala.collection.mutable.HashSet as MutSet
import scala.annotation.tailrec

object day5 extends Day:

  useExample = false

  def press(value: Long, btn: String): Long =
    btn match
      case "[bksp]" => value / 10
      case "[oct]" => value.toOctalString.toLong
      case s"[$a->$b]" => value.toString.map(c => if c == a.head then b.head else c).toLong
      case s"[/$a]" => value / a.toLong
      case s"[*$a]" => value * a.toLong
      case s"[$a]" => value * 10 + a.toLong
      case a => sys.error(s"unhandled button $a")

  def pressRecursively(buttons: Vector[String]): Long =
    val seen = MutSet(0L)
    @tailrec
    def rec(acc: HashSet[Long]): Long =
      if acc.isEmpty then seen.sum
      else
        val newAcc = acc.flatMap(x =>
          seen += x
          buttons.map(press(x, _)).distinct.filter(n => n / 10000 == 0 && !seen(n))
        )
        rec(newAcc)
    rec(HashSet(0L))
    

  def partOne(lines: IndexedSeq[String]): Long =
    val buttons = lines.head.split(" ")
    val buttonCombos =
      for
        btn1 <- buttons
        btn2 <- buttons
        btn3 <- buttons
      yield
        Vector(btn1, btn2, btn3)
    buttonCombos.map(_.foldLeft(0L)(press)).distinct.sum

  def partTwo(lines: IndexedSeq[String]): Long =
    pressRecursively(lines.head.split(" ").toVector)

end day5
