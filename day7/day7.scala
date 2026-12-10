import org.ojalgo.optimisation.{ExpressionsBasedModel, Variable}

object day7 extends Day:
  
  useExample = false

  extension [A](a: (A, A))
    def x = a(0)
    def y = a(1)

  def registerVariables(model: ExpressionsBasedModel, lines: IndexedSeq[String]) =
    extension (acc: Map[String, (Variable, Variable)])
      def addID(id: String) =
        if acc.contains(id) then acc
        else
          acc.updated(id, (
            model.newRealVariable(s"${id}_x"),
            model.newRealVariable(s"${id}_y"),
          ))

    lines.foldLeft(Map.empty[String, (Variable, Variable)]):
      case (acc, s"$id is at $_,$_") => acc.addID(id)
      case (acc, s"$id is $_,$_ from $from") => acc.addID(id).addID(from)
      case (acc, s"$id is between $a and $b") => acc.addID(id).addID(a).addID(b)
      case _ => sys.error("unreachable")
  end registerVariables

  def addConstraints(
      model: ExpressionsBasedModel,
      lines: IndexedSeq[String],
      byNameVars: Map[String, (Variable, Variable)]
  ) =
    lines.foreach:
      case s"$id is at $x,$y" =>
        byNameVars(id).x.level(x.toDouble)
        byNameVars(id).y.level(y.toDouble)

      case s"$id is $x,$y from $from" =>
        // ID = From + (x,y) <=> (1)ID + (-1)From = (x,y)
        model.newConstraint(s"${id}_from_${from}_x")
          .level(x.toDouble)
          .set(byNameVars(id).x, 1)
          .set(byNameVars(from).x, -1)
        model.newConstraint(s"${id}_from_${from}_y")
          .level(y.toDouble)
          .set(byNameVars(id).y, 1)
          .set(byNameVars(from).y, -1)

      case s"$id is between $a and $b" =>
        // ID = (A + B) / 2 <=> (2)ID = A + B <=> (2)ID + (-1)A + (-1)B = 0
        model.newConstraint(s"${id}_between_${a}_${b}_x")
          .level(0)
          .set(byNameVars(id).x, 2)
          .set(byNameVars(a).x, -1)
          .set(byNameVars(b).x, -1)
        model.newConstraint(s"${id}_between_${a}_${b}_y")
          .level(0)
          .set(byNameVars(id).y, 2)
          .set(byNameVars(a).y, -1)
          .set(byNameVars(b).y, -1)

      case _ => sys.error("unreachable")

  end addConstraints

  def solveFor(id: String, lines: IndexedSeq[String]): (Long, Long) =
    val model = ExpressionsBasedModel()
    val byNameVars = registerVariables(model, lines)
    addConstraints(model, lines, byNameVars)
    val result = model.minimise()
    if result.isFeasible then
      (byNameVars(id).x.doubleValue.round, byNameVars(id).y.doubleValue.round)
    else
      sys.error("impossible to solve")
  
  override def partOne(lines: IndexedSeq[String]) = solveFor("SHOVEL", lines)
  override def partTwo(lines: IndexedSeq[String]) = solveFor("X", lines)

end day7
