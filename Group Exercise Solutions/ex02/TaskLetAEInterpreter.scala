package exercises.ex02substitution

sealed trait LetArithmeticExpressions
type LAE = LetArithmeticExpressions
case class Num(n: Int)                                  extends LAE
case class Add(lhs: LAE, rhs: LAE)                      extends LAE
case class Let(name: String, namedExpr: LAE, body: LAE) extends LAE
case class Id(name: String)                             extends LAE

/*
 * Task: Analyzing Programs
 */
object ProgramAnalysis {

  /*
   * 1) Write a function 'progSize' that counts the number of AST nodes in a program.
   */

  def progSize(p: LAE): Int = //// SOLUTION: start
    p match {
      case Num(_)          => 1
      case Id(_)           => 1
      case Add(e1, e2)     => 1 + progSize(e1) + progSize(e2)
      case Let(_, e, body) => 1 + progSize(e) + progSize(body)
    }
  //// SOLUTION: end

  /*
   * 2) Write a function 'freevars' that collects the free (unbound) variables of a program.
   */

  def freeVars(p: LAE): Set[String] = //// SOLUTION: start
    p match {
      case Num(_)          => Set.empty
      case Id(x)           => Set(x)
      case Add(e1, e2)     => freeVars(e1) ++ freeVars(e2)
      case Let(x, e, body) => freeVars(e) ++ (freeVars(body) - x)
    }
  //// SOLUTION: end

  /*// SOLUTION: placeholder
   */
  //// SOLUTION: start
  def main(args: Array[String]): Unit = {
    val prog = Let("x", Add(Num(6), Num(3)), Add(Id("x"), Num(1)))

    println(progSize(prog))
    println(freeVars(prog))
  }
  //// SOLUTION: end

  /** Generates an id that is not contained in the `known` set of ids.
    * The generated name is similar to `id` for better readability
    */
  def deriveFreshName(id: String, known: Set[String]): String =
      def rec(count: Int): String =
          val newName = s"$id-$count"
          if known.contains(newName)
          then rec(count + 1)
          else newName
      if known.contains(id) then rec(0) else id

}

/*
 * Task: Equivalence of Programs
 */
object LetAEInterpreter {

  /*
   * 0) Is this interpreter eager or lazy?
   */
  def interp(expr: LAE): Int = expr match {
    case Num(n)                             => n
    case Add(lhs, rhs)                      => interp(lhs) + interp(rhs)
    case Let(boundId, namedExpr, boundExpr) =>
      //// SOLUTION: insert
      // Answer: We substitute the namedExpr without evaluating --> lazy interpreter
      //// SOLUTION: end
      interp(subst(boundExpr, boundId, namedExpr))

    case Id(name) => sys.error("found unbound id " + name)
  }

  /*
   * 1) Would you say that the programs program1 and program2 are equal?
   *    What type of equivalences can you think of?
   */
  val program1: Let =
    Let("x", Num(2), Let("y", Num(3), Add(Id("x"), Id("y"))))

  val program2: Let =
    Let("x", Num(2), Let("y2", Num(3), Add(Id("x"), Id("y2"))))

  val program3: Num = Num(5)

  /*// SOLUTION: placeholder
   */
  //// SOLUTION: start
  /*
   * We talked about three types of	equality:
   * - behavioral equivalence: When two programs evaluate to the same result then they are equal. In that sense, all three
   *   programs are equal. This equality definition blanks out the computation time that is needed for evaluating an
   *   expression.
   * - exact equivalence: Two programs are equal if they match exactly. None of the three provided programs are exactly
   *   equal to the other programs. This type of equality is often too restrictive to be useful.
   * - alpha equivalence: Two programs are equal when they match up to renaming of bound variables. Alpha equivalence
   *   is an important equivalence in the field of programming languages. But the importance of alpha equivalence is
   *   not just so that we can ignore the choice of bound variable names. We will see in that in the next task.
   */
  //// SOLUTION: end

  /*
   * 2) Would you say that the programs program1b and program2b are equal?
   *    What is the problem?
   */
  val program1b: Let =
    Let("x", Id("y"), Let("y", Num(3), Add(Id("x"), Id("y"))))

  val program2b: Let =
    Let("x", Id("y"), Let("y2", Num(3), Add(Id("x"), Id("y2"))))

  /*
   * 3) Update subst below such that program1b and program2b behave the same.
   * Hint: You only need to change the Let case.
   * The `freeVars` and `deriveFreshName` functions from above are useful to systematically fix the issue.
   */

  def subst(expr: LAE, substId: String, value: LAE): LAE = expr match {
    case Num(_) => expr

    case Add(lhs, rhs) =>
      Add(subst(lhs, substId, value), subst(rhs, substId, value))

    case Let(boundId, namedExpr, boundExpr) =>
      /*// SOLUTION: placeholder
      val substNamedExpr = subst(namedExpr, substId, value)
      if boundId == substId then
        Let(boundId, substNamedExpr, boundExpr)
      else
        Let(boundId, substNamedExpr, subst(boundExpr, substId, value))
       */
      //// SOLUTION: start
      /*  */
      val freshName    = ProgramAnalysis.deriveFreshName(boundId, ProgramAnalysis.freeVars(value) + substId)
      val alphaRenamed = subst(boundExpr, boundId, Id(freshName))
      Let(freshName, subst(namedExpr, substId, value), subst(alphaRenamed, substId, value))
    //// SOLUTION: end

    case Id(name) =>
      if substId == name
      then value
      else expr
  }

  /*// SOLUTION: placeholder
   */
  //// SOLUTION: start
  /*
   * These two programs evaluate differently with our current interpreter implementation.
   * program1b evaluates to 6
   * program2b does not evaluate (unbound identifier)
   *
   * The problem is that in the first case we are allowed to substitute an expression (Id("y")) that has y as a free
   * variable for x in a place where y is bound.
   *
   * We can change the substitution to check for that case (see above)
   */

  def main(args: Array[String]): Unit =
    println(interp(program1b))
  //// SOLUTION: end

}
